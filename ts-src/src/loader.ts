// Browser loader wiring: refuse to play while another tab does, in a browser
// without WebAssembly's tail calls and in one that denies the page its storage,
// instantiate the LambdaHack wasm reactor with an in-memory WASI shim and the
// generated JSFFI glue, hook up frame and overlay submission, screenshots,
// the startup payload + keyboard, then start the game with the options the
// URL parameters set and say on the page how it ended, and in the benchmark
// mode report its frame timings on the console. Mirrors ../run-wasm-game.mjs
// (the Node driver for the reactor), but paints a canvas instead of recording
// frames. Not unit-tested.

import {
  WASI,
  OpenFile,
  File,
  ConsoleStdout,
  PreopenDirectory,
} from "@bjorn3/browser_wasi_shim";
import {
  mountTerminal,
  type MouseHandler,
  type OverlayFonts,
  type WheelHandler,
} from "./terminal.js";
import { leaveFullscreen, mountFullscreen } from "./fullscreen.js";
import { rejectionMessage, urlOptions } from "./url-options-core.js";
import { frameTimer, summarize, timingReport } from "./frame-timing-core.js";
import {
  NO_STORAGE,
  NO_TAIL_CALLS,
  hasStorage,
  hasTailCalls,
} from "./wasm-features-core.js";
import { ALREADY_RUNNING, whenShown, withSaveLock } from "./save-lock-core.js";
import { uncaughtError } from "./uncaught-core.js";

interface LhExports {
  memory: WebAssembly.Memory;
  lhStart: () => Promise<void>;
  // A sync export, so that it decides the key's default action before the
  // keydown dispatch returns.
  lhKey: (e: KeyboardEvent) => void;
  // Taking what terminal.ts's handlers pass.
  lhWheel: (...a: Parameters<WheelHandler>) => Promise<void>;
  lhMouseUp: (...a: Parameters<MouseHandler>) => Promise<void>;
}

// The startup payload Wasm.hs's startup hands lhConfigure: named fields, each
// present when the engine has its value, any others ignored.
interface StartupPayload {
  // The scale Fonts.hs's resolveFonts multiplies every font size by.
  allFontsScale?: number;
  // The chosen fontset's fonts but the map font, each a file deployed beside
  // the page and a size in CSS pixels, that scale applied.
  fonts?: OverlayFonts;
}

declare global {
  // eslint-disable-next-line no-var
  var lhSubmitOverlays:
    ((addr: number, len: number, w: number) => void) | undefined;
  // eslint-disable-next-line no-var
  var lhSubmitFrame: ((addr: number, w: number, h: number) => void) | undefined;
  // eslint-disable-next-line no-var
  var lhPrintScreen: ((name: string) => void) | undefined;
  // eslint-disable-next-line no-var
  var lhConfigure: ((json: string) => void) | undefined;
}

// Its promise settles when the game ends, since the save lock is held until
// then.
async function main(): Promise<void> {
  const screen = document.getElementById("screen");
  if (!screen) throw new Error("missing #screen element");
  const options = urlOptions(location.search);
  // A benchmark game needs no storage, saving only when the player asks.
  const missing = !hasTailCalls((bytes) => WebAssembly.validate(bytes))
    ? NO_TAIL_CALLS
    : !options.benchmark && !hasStorage(() => localStorage)
      ? NO_STORAGE
      : undefined;
  if (missing) {
    showEnd(missing, RED);
    return;
  }

  // The script of index.html that WasmFile.hs calls, or the first save would be
  // what finds it missing.
  if (!("LZString" in globalThis))
    throw new Error("cannot load lz-string.min.js");

  // In-memory filesystem: stdin, console stdout/stderr, and a writable root
  // for the game's data dir (/LambdaHack). Contents here are NOT retained
  // across loads, but that's fine: save-file persistence is handled separately
  // by WasmFile.hs, which talks to localStorage directly via JSFFI and never
  // touches this filesystem at all. Only genuinely throwaway/scratch I/O should
  // end up going through this.
  const fds = [
    new OpenFile(new File([])),
    ConsoleStdout.lineBuffered((line) => console.log("[lh]", line)),
    ConsoleStdout.lineBuffered((line) => console.warn("[lh]", line)),
    new PreopenDirectory("/", new Map()),
  ];
  for (const w of options.warnings) console.warn("LambdaHack:", w);
  // The shim's debug logger is on unless told otherwise.
  const wasi = new WASI(["LambdaHack", ...options.args], [], fds, {
    debug: false,
  });

  // The module is compiled as it downloads, and the glue fetched meanwhile;
  // a static server that does not serve .wasm as application/wasm fails the
  // streaming compile, and then the bytes are compiled whole.
  const url = "./LambdaHack.wasm";
  const [mod, jsffi] = await Promise.all([
    WebAssembly.compileStreaming(fetchFile(url)).catch(async () => {
      const file = await fetchFile(url);
      return WebAssembly.compile(
        await file.arrayBuffer().catch(cannotLoad(url)),
      );
    }),
    // @ts-expect-error made by post-link.mjs at build time, served alongside.
    import("./ghc_wasm_jsffi.mjs"),
  ]);
  const jsffiFactory = jsffi.default;
  const importExports: Record<string, unknown> = {};
  const inst = await WebAssembly.instantiate(mod, {
    wasi_snapshot_preview1: wasi.wasiImport,
    ghc_wasm_jsffi: jsffiFactory(importExports),
  });
  Object.assign(importExports, inst.exports);

  const lh = inst.exports as unknown as LhExports;
  const timer = options.benchmark ? frameTimer() : undefined;
  // Until the game ends, input is the game's. After that lhKey would still keep
  // from the browser the very keys that reload the page.
  let playing = true;
  const term = mountTerminal(
    screen,
    () => lh.memory,
    (e) => {
      if (playing) lh.lhKey(e);
    },
    (...a) => {
      if (playing) void lh.lhWheel(...a);
    },
    (...a) => {
      if (playing) void lh.lhMouseUp(...a);
    },
    timer,
  );
  globalThis.lhSubmitOverlays = (addr, len, w) =>
    term.submitOverlays(addr, len, w);
  globalThis.lhSubmitFrame = (addr, w, h) => term.submitFrame(addr, w, h);
  globalThis.lhPrintScreen = (name) => term.printScreen(name);
  // Whether the engine has resolved its options and fonts and configured the
  // page, which it does before the first frame.
  let configured = false;
  globalThis.lhConfigure = (json) => {
    configured = true;
    const payload = JSON.parse(json) as StartupPayload;
    if (payload.allFontsScale !== undefined)
      term.setFontScale(payload.allFontsScale);
    if (payload.fonts !== undefined) term.setFonts(payload.fonts);
  };
  const banner = document.getElementById("banner");
  mountFullscreen(
    document.getElementById("fsToggle"),
    screen,
    banner ? [banner] : [],
  );

  wasi.initialize(
    inst as unknown as {
      exports: { memory: WebAssembly.Memory; _initialize?: () => unknown };
    },
  );
  // Mirrors Dom.hs's replaceChild_ of the "pleaseWait" placeholder: drop the
  // loading message only once everything is wired and about to start, not
  // before, so it stays visible for the whole duration of a slow load.
  document.getElementById("status")?.remove();
  // lhStart's promise settles when the game ends: resolved is a finished game,
  // Main.hs's lhStart catching a clean exit's ExitSuccess, and rejected is a
  // crash. A fault that escapes the promise is a crash, too, and the promise
  // may never settle then. The page says which, since its screen goes on
  // showing the last frame. A rejection before the page is configured, with
  // allowlisted URL parameters given, is taken for the game refusing them:
  // its options parser rejecting a value, or a fontset it parsed failing
  // to resolve; the page names them, the engine's own message going to the
  // console. In the benchmark mode the frame timings are reported however the
  // game ended.
  const end = (say: () => void) => {
    // What follows the first end follows from it.
    if (!playing) return;
    playing = false;
    if (timer)
      console.log("LambdaHack:", timingReport(summarize(timer.samples)));
    say();
  };
  const crashed = (e: unknown) =>
    showFailure("The game crashed", e, " Reload the page to play again.");
  const fault = uncaughtError(window).catch((e: unknown) =>
    end(() => crashed(e)),
  );
  try {
    await Promise.race([
      fault,
      lh.lhStart().then(
        () => end(() => showEnd(FINISHED)),
        (e: unknown) =>
          end(() => {
            if (configured || options.params.length === 0) crashed(e);
            else {
              console.error(e);
              showEnd(rejectionMessage(options.params), RED);
            }
          }),
      ),
    ]);
  } finally {
    playing = false;
    // The glue enters the reactor by these, and after an error that escapes the
    // promise it would go on: the reactor would keep a processor core busy
    // until the page goes and could write a save beside the game of another
    // tab, the save lock being let go here.
    for (const name in importExports) importExports[name] = () => {};
  }
}

// Fetches a file beside the page. A server's refusal is no failure of fetch,
// and its error page would then be compiled in place of the file.
async function fetchFile(url: string): Promise<Response> {
  const r = await fetch(url).catch(cannotLoad(url));
  return r.ok ? r : cannotLoad(url)(`HTTP ${r.status}`);
}

// Fails naming a file, which the error of a fetch or of a download that breaks
// off does not.
function cannotLoad(url: string): (why: unknown) => never {
  return (why) => {
    const reason = why instanceof Error ? why.message : String(why);
    throw new Error(`cannot load ${url} (${reason})`);
  };
}

const FINISHED = "The game has ended. Reload the page to play again.";
const RED = "#d50505"; // From the game's own palette

// Says how the game ended in place of the banner's text and of the loading
// message, leaving fullscreen first, since fullscreen hides the banner.
function showEnd(text: string, color?: string): void {
  leaveFullscreen();
  document.getElementById("status")?.remove();
  const bannerText = document.getElementById("bannerText");
  if (!bannerText) return;
  bannerText.textContent = text;
  if (color) bannerText.style.color = color;
}

// Says a failure in the banner, in red, the error itself going to the console.
function showFailure(what: string, e: unknown, after = ""): void {
  console.error(e);
  const message = e instanceof Error ? e.message : String(e);
  showEnd(`${what}: ${message}. See console for details.${after}`, RED);
}

void whenShown(document).then(() =>
  withSaveLock(
    navigator.locks,
    // A failure before lhStart's promise exists, the loading message removed or
    // not, is said in the banner too.
    () =>
      main().catch((e: unknown) => {
        // A file may be missing since a deploy replaced it: hash-names.mjs.
        showFailure(
          "LambdaHack failed to start",
          e,
          " Reload the page to try again.",
        );
      }),
    () => showEnd(ALREADY_RUNNING, RED),
    {
      events: window,
      // In an order that does not depend on the browser's.
      saves: () => JSON.stringify(Object.entries(localStorage).sort()),
      reload: () => location.reload(),
    },
  ),
);
