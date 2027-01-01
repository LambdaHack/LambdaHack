// Renderer wiring: one <canvas>, repainted from the engine's Word32 frame
// buffer and its overlays through the pure draw-op cores (terminal-core's
// cellRunOps, overlay-core's overlayOps) and a thin interpreter of their
// ops below. Per-cell diffing skips unchanged cells (the engine sends full
// frames) but those the last frame's overlays covered. Given a frame timer,
// it times each painted frame from its submission (frame-timing-core). Its
// input forwarding is tested under jsdom (terminal-input.test.ts), and so is
// when it paints (terminal-paint.test.ts); the rendering decisions live in
// terminal-core and overlay-core, and the key ones in Haskell.

import {
  XHAIR_CURSOR_HOTSPOT_X,
  XHAIR_CURSOR_HOTSPOT_Y,
  XHAIR_CURSOR_URL,
} from "./generated/cursor.js";
import {
  altModifier,
  cellMetrics,
  cellPosition,
  cellRunOps,
  faceBaseline,
  lineBox,
  MEASURED_PX,
  measuredPx,
  placeLetters,
  pointerPoint,
  wheelTurn,
  type CellMetrics,
  type DrawOp,
  type Face,
  type Letter,
  type LineBox,
  type PlacedText,
  type WheelState,
} from "./terminal-core.js";
import {
  NO_OVERLAYS,
  decodeFrameLayout,
  overlaidCells,
  overlayOps,
  type FrameLayout,
} from "./overlay-core.js";
import { calculateFontScale, scaleFontSize } from "./fullscreen-core.js";
import type { FrameTimer } from "./frame-timing-core.js";

export interface Terminal {
  submitOverlays(addr: number, len: number, w: number): void;
  submitFrame(addr: number, w: number, h: number): void;
  printScreen(name: string): void;
  setFontScale(scale: number): void;
  setFonts(fonts: OverlayFonts): void;
}

// A font the startup payload names: a file deployed beside the page, and its
// size in pixels at scale 1.
export interface FontSpec {
  file: string;
  size: number;
}

// The startup payload's fonts, by the face each is, any of them absent.
export type OverlayFonts = Partial<Record<OverlayFace, FontSpec>>;

type OverlayFace = Exclude<Face, "map">;

const OVERLAY_FACES: readonly OverlayFace[] = [
  "propRegular",
  "propBold",
  "mono",
];

// Takes the event itself: the handler reads the key and modifiers off it and
// decides whether the browser keeps its default action.
export type KeyHandler = (e: KeyboardEvent) => void;

// x is the 0-based PointUI column, in half-cells as Sdl.hs's pointTranslate
// gives it, and y the 0-based screen row; deltaY is 1 for a turn downwards and
// -1 for one upwards.
export type WheelHandler = (
  x: number,
  y: number,
  deltaY: number,
  ctrl: boolean,
  shift: boolean,
  alt: boolean,
  meta: boolean,
) => void;

export type MouseHandler = (
  x: number,
  y: number,
  button: number,
  ctrl: boolean,
  shift: boolean,
  alt: boolean,
  meta: boolean,
) => void;

// The map font, and its size in pixels at scale 1, its bitmap's native size.
const FONT_FAMILY = "lambdaHackFont";
const FONT_PX = 16;

// The CSS family each face is declared under, the map font's by index.html.
const FACE_FAMILY: Record<Face, string> = {
  map: FONT_FAMILY,
  propRegular: "lambdaHackPropRegular",
  propBold: "lambdaHackPropBold",
  mono: "lambdaHackMono",
};

// A prev entry no frame word equals, so that the diff repaints its cell.
const REPAINT = 0xffffffff;

// The scale the fonts are drawn at, how many device pixels a pixel of their
// sizes takes, and the map's cell in device pixels where the font's height is
// not to give it.
interface FontScaling {
  scale: number;
  unit: number;
  cell?: number;
}

// A frame and its overlays, as submitted.
interface Frame {
  buf: Uint32Array;
  w: number;
  h: number;
  layout: FrameLayout;
}

export function mountTerminal(
  container: HTMLElement,
  getMemory: () => WebAssembly.Memory,
  onKey: KeyHandler,
  onWheel: WheelHandler,
  onMouseUp: MouseHandler,
  timer?: FrameTimer,
): Terminal {
  let cols = 0;
  let rows = 0;
  let dpr = 0;
  // The engine's allFontsScale, and the scaling the canvas was laid out at.
  let fontScale = 1;
  let laidOut: FontScaling = { scale: 0, unit: 0 };
  // The map font's cell at FONT_PX device pixels, measured as the font loads.
  let baseCell = 0;
  let metrics: CellMetrics | null = null;
  let prev = new Uint32Array(0);
  let lastFrame: Frame | null = null;
  // The cells the last frame's overlays drew over.
  let overlaid: number[] = [];
  let hasFocusedOnce = false;
  let fontLoaded = false;
  // The startup payload's fonts, and how many of them are still loading.
  let fontSpecs: OverlayFonts = {};
  let facesLoading = 0;
  // The face the context's font is set to, if known, the line boxes of the
  // faces measured since a font last settled, and the letters measured since
  // then at the current layout.
  let currentFace: Face | null = null;
  let lineBoxes: Partial<Record<Face, LineBox>> = {};
  let letters: Partial<Record<Face, Map<string, Letter>>> = {};

  const canvas = document.createElement("canvas");
  canvas.width = 0;
  canvas.height = 0;
  container.appendChild(canvas);
  // Not opaque: on an opaque canvas both browsers draw text with subpixel
  // antialiasing, which blends colours into the map's pixel font.
  const ctx = canvas.getContext("2d")!;
  // SDL2's crosshair pointer, generated from the same art (MouseCursor.hs); the
  // keyword is the fallback where the image fails to load.
  container.style.cursor =
    `url(${XHAIR_CURSOR_URL})` +
    ` ${XHAIR_CURSOR_HOTSPOT_X} ${XHAIR_CURSOR_HOTSPOT_Y}, crosshair`;

  function focusTerminal(): void {
    container.focus();
  }

  // The scaling a w by h frame is to be drawn at now. In a window the scale is
  // allFontsScale and a font's pixels are CSS ones. In fullscreen, as Sdl.hs's
  // fitPicture has it, they are the screen's, and the scale is the largest
  // one at which the grid fits it, in the cell of that fit, since in a zoomed
  // Firefox a font's height may come out a pixel short. The screen is measured
  // by the box of the fullscreen element, since a zoomed viewport may be a
  // fraction of a CSS pixel wider than innerWidth says, enough to lose a size
  // of the cell.
  function fontScaling(w: number, h: number): FontScaling {
    const ratio = window.devicePixelRatio;
    const full = document.fullscreenElement;
    if (!full) return { scale: fontScale, unit: ratio };
    const { width, height } = full.getBoundingClientRect();
    const scale = calculateFontScale(
      w,
      h,
      baseCell,
      Math.round(width * ratio),
      Math.round(height * ratio),
    );
    return { scale, unit: 1, cell: Math.round(scale * baseCell) };
  }

  // The map's cell where the map font is drawn in the CSS font given, as high
  // as the font or as given.
  function mapCell(font: string, height?: number): CellMetrics {
    ctx.font = font;
    const tm = ctx.measureText("M");
    return cellMetrics(
      tm.fontBoundingBoxAscent,
      tm.fontBoundingBoxDescent,
      height,
    );
  }

  // Size the canvas for a w by h frame at the scaling given and the current
  // devicePixelRatio: the backing store in device pixels, cols * boxSize by
  // rows * boxSize, boxSize the map's cell at that scaling, and the CSS size
  // that divided by devicePixelRatio, so that a device pixel shows one of the
  // backing store's.
  function layOut(w: number, h: number, scaling: FontScaling): void {
    cols = w;
    rows = h;
    dpr = window.devicePixelRatio;
    laidOut = scaling;
    const font = faceFont("map");
    const m = mapCell(font, scaling.cell);
    metrics = m;
    // Resizing the backing store resets the context's state.
    canvas.width = w * m.boxSize;
    canvas.height = h * m.boxSize;
    canvas.style.width = `${canvas.width / dpr}px`;
    canvas.style.height = `${canvas.height / dpr}px`;
    ctx.font = font;
    currentFace = "map";
    letters = {};
    ctx.textAlign = "center";
    ctx.textBaseline = "alphabetic";
    ctx.lineWidth = 1;
    // Force a full repaint of the new canvas.
    prev = new Uint32Array(w * h).fill(REPAINT);
    overlaid = [];
    if (!hasFocusedOnce) {
      hasFocusedOnce = true;
      // The fresh-load focus, tied to the first frame painted; the pageshow
      // listener below says why it is needed besides that listener.
      focusTerminal();
    }
  }

  // The size a face is drawn at at the current layout, in device pixels: the
  // map font at FONT_PX times the scale, not rounded as Fonts.hs rounds it,
  // since R13 (docs/wasm-frontend-unified-plan.md, B.18) is to say how a
  // fractional size is; the others at the sizes the startup payload gives them,
  // scaled as Fonts.hs scales them; and a face it does not name at the map
  // font's size.
  function faceSize(face: Face): number {
    const { scale, unit } = laidOut;
    const spec = face === "map" ? undefined : fontSpecs[face];
    return (spec ? scaleFontSize(scale, spec.size) : FONT_PX * scale) * unit;
  }

  // The CSS font of a face, at the size it is drawn at unless given another.
  function faceFont(face: Face, size = faceSize(face)): string {
    return `${size}px ${FACE_FAMILY[face]}, monospace`;
  }

  function setFace(face: Face): void {
    if (face === currentFace) return;
    ctx.font = faceFont(face);
    currentFace = face;
  }

  // What the canvas measures of a text in a face, at the size it is drawn at
  // unless given another, its ink from the text's left edge.
  function measure(face: Face, text: string, size?: number): TextMetrics {
    ctx.save();
    ctx.font = faceFont(face, size);
    ctx.textAlign = "left";
    const tm = ctx.measureText(text);
    ctx.restore();
    return tm;
  }

  // An overlay face's baseline in a cell at the current layout.
  function baselineOf(face: Face): number {
    const box = (lineBoxes[face] ??= lineBox(measure(face, "M", MEASURED_PX)));
    const size = faceSize(face);
    return faceBaseline(
      metrics!.boxSize,
      box.ascent * size,
      box.descent * size,
    );
  }

  // A letter of an overlay face at the current layout. Its ink is measured at
  // the size it is drawn at, Chromium's being less exact at a large one.
  function letterOf(face: Face, char: string): Letter {
    const known = (letters[face] ??= new Map<string, Letter>());
    let letter = known.get(char);
    if (!letter) {
      const large = measure(face, char, MEASURED_PX);
      const drawn = measure(face, char);
      letter = {
        advance: (large.width / measuredPx(large)) * faceSize(face),
        left: drawn.actualBoundingBoxLeft,
        right: drawn.actualBoundingBoxRight,
      };
      known.set(char, letter);
    }
    return letter;
  }

  // A text's letters in an overlay face, placed at the current layout.
  function place(face: Face, text: string): PlacedText {
    return placeLetters([...text].map((char) => letterOf(face, char)));
  }

  // The thin interpreter of the draw ops over the 2D context.
  function draw(ops: DrawOp[]): void {
    for (const op of ops) {
      switch (op.kind) {
        case "fill":
          ctx.fillStyle = op.color;
          ctx.fillRect(op.x, op.y, op.w, op.h);
          break;
        case "text":
        case "letters":
          // Set outside save, so that restore keeps it.
          setFace(op.face);
          ctx.save();
          ctx.beginPath();
          ctx.rect(op.x, op.y, op.w, op.h);
          ctx.clip();
          ctx.fillStyle = op.color;
          if (op.kind === "text") {
            ctx.fillText(op.text, op.x + op.w / 2, op.y + op.baseline);
          } else {
            ctx.textAlign = "left";
            [...op.text].forEach((char, i) =>
              ctx.fillText(char, op.x + op.xs[i], op.y + op.baseline),
            );
          }
          ctx.restore();
          break;
        case "stroke":
          // A one-pixel line is centred on its path, so the path runs half a
          // pixel inside the rectangle's edge.
          ctx.strokeStyle = op.color;
          ctx.strokeRect(op.x + 0.5, op.y + 0.5, op.w - 1, op.h - 1);
          break;
      }
    }
  }

  // Paint one already-snapshotted frame's changed cells, each stretch of them
  // within a row as one cell run, and then all its overlays, as Sdl.hs draws
  // them over its map. Deferred to requestAnimationFrame by submitFrame()
  // below, batching same-tick calls into a single browser paint, mirroring
  // Dom.hs's requestAnimationFrame_/newRequestAnimationFrameCallbackSync.
  function applyFrame(frame: Frame): void {
    const { buf, w, h, layout } = frame;
    const scaling = fontScaling(w, h);
    if (
      w !== cols ||
      h !== rows ||
      window.devicePixelRatio !== dpr ||
      scaling.scale !== laidOut.scale ||
      scaling.unit !== laidOut.unit ||
      scaling.cell !== laidOut.cell
    )
      layOut(w, h, scaling);
    const m = metrics!;
    // The map under the last frame's overlays is repainted, changed or not.
    for (const i of overlaid) prev[i] = REPAINT;
    let i = 0;
    while (i < buf.length) {
      if (buf[i] === prev[i]) {
        i++;
        continue;
      }
      const { col, row } = cellPosition(i, cols);
      const rowEnd = i - col + cols;
      let end = i + 1;
      while (end < rowEnd && buf[end] !== prev[end]) end++;
      const words = buf.subarray(i, end);
      prev.set(words, i);
      draw(cellRunOps({ col, row, words }, m));
      i = end;
    }
    const ops = overlayOps(layout, cols, m, baselineOf, place);
    draw(ops);
    overlaid = overlaidCells(ops, m, cols, rows);
    lastFrame = frame;
  }

  let pendingFrame: Frame | null = null;
  let rafHandle: number | null = null;
  // Screenshots asked for while a frame was pending, taken after its paint.
  let pendingPrints: string[] = [];

  // Whether the pending frame has proportional or mono overlays and any of the
  // faces, be it one it draws them in or not, is still loading: measureText and
  // fillText would use a fallback before a face loads.
  function awaitsFaces(): boolean {
    if (facesLoading === 0 || !pendingFrame) return false;
    const { prop, mono } = pendingFrame.layout;
    return prop.length + mono.length > 0;
  }

  // Paints wait for the map font, and a frame for the faces of its overlays,
  // also where it is submitted after the paint is scheduled.
  function schedulePaint(): void {
    if (rafHandle !== null || !fontLoaded || awaitsFaces()) return;
    rafHandle = requestAnimationFrame(() => {
      rafHandle = null;
      if (awaitsFaces()) return;
      const frame = pendingFrame;
      pendingFrame = null;
      if (frame) {
        applyFrame(frame);
        timer?.painted(performance.now());
      }
      const prints = pendingPrints;
      pendingPrints = [];
      for (const name of prints) savePng(name);
    });
  }

  // Offer the canvas as a PNG download under `name`, the backing store as it
  // is, whatever size CSS shows it at.
  function savePng(name: string): void {
    canvas.toBlob((blob) => {
      if (!blob) return;
      const url = URL.createObjectURL(blob);
      const a = document.createElement("a");
      a.href = url;
      a.download = name;
      document.body.appendChild(a);
      a.click();
      a.remove();
      // Revoked later, not at once: the download the click starts may still be
      // reading it.
      setTimeout(() => URL.revokeObjectURL(url), 60_000);
    }, "image/png");
  }

  // Under --printEachScreen the engine asks for a frame's screenshot right
  // after submitting the frame, before its paint, so a print with a frame
  // pending waits for that paint, or it would save the frame before.
  function printScreen(name: string): void {
    if (pendingFrame) pendingPrints.push(name);
    else savePng(name);
  }

  // The overlays submitted for the frame to be submitted next: their words and
  // the width of the screen they were laid out for.
  let pendingOverlays: { words: Uint32Array; w: number } | null = null;

  // Snapshots a frame's overlays, which the engine submits before the frame and
  // only where it has any, for submitFrame to pair with that frame.
  function submitOverlays(addr: number, len: number, w: number): void {
    // Snapshot synchronously, as submitFrame does its buffer.
    const words = new Uint32Array(getMemory().buffer, addr, len).slice();
    pendingOverlays = { words, w };
  }

  // Snapshots the framebuffer and schedules a render; does not paint
  // synchronously itself (see applyFrame, deferred via rAF).
  function submitFrame(addr: number, w: number, h: number): void {
    timer?.submitted(performance.now());
    // Snapshot synchronously: the wasm buffer at `addr` is only valid for the
    // duration of this call (Wasm.hs's display uses an `unsafe` FFI import
    // specifically so the GC can't move/reuse it mid-call). Reading it from a
    // later rAF callback would risk reading stale/reused memory, so only the
    // drawing work in applyFrame is deferred, not the read.
    const buf = new Uint32Array(getMemory().buffer, addr, w * h).slice();
    const overlays = pendingOverlays;
    pendingOverlays = null;
    const layout = overlays
      ? decodeFrameLayout(overlays.words, overlays.w, w)
      : NO_OVERLAYS;
    pendingFrame = { buf, w, h, layout };
    schedulePaint();
  }

  document.fonts
    .load(`${FONT_PX}px ${FONT_FAMILY}`)
    .catch((e: unknown) => console.warn("[lh] map font failed to load", e))
    .finally(() => {
      baseCell = mapCell(`${FONT_PX}px ${FONT_FAMILY}, monospace`).boxSize;
      fontLoaded = true;
      schedulePaint();
    });

  // Paint the last frame again, unless another is about to be painted.
  function repaint(): void {
    if (!lastFrame || pendingFrame) return;
    pendingFrame = lastFrame;
    schedulePaint();
  }

  // A browser that loses the canvas's context, as when the GPU is reset,
  // restores it blank and in its default state, so the next paint lays the
  // canvas out anew.
  canvas.addEventListener("contextrestored", () => {
    cols = 0;
    repaint();
  });

  // Browser zoom changes devicePixelRatio: repaint the last frame at the new
  // one, which applyFrame lays the canvas out for, rather than leave the
  // browser to resample it. The query matches the ratio it was made at, so each
  // change is caught once and a new query made.
  function watchPixelRatio(): void {
    window
      .matchMedia(`(resolution: ${window.devicePixelRatio}dppx)`)
      .addEventListener(
        "change",
        () => {
          repaint();
          watchPixelRatio();
        },
        { once: true },
      );
  }
  watchPixelRatio();
  // Likewise where fullscreen is entered or left, and where the viewport then
  // changes, as when the window moves to another monitor.
  document.addEventListener("fullscreenchange", repaint);
  window.addEventListener("resize", repaint);

  // The engine's point under a mouse event; nothing before the first paint.
  function pointUnder(e: MouseEvent): { x: number; y: number } | null {
    const r = canvas.getBoundingClientRect();
    if (!metrics || r.width === 0 || r.height === 0) return null;
    return pointerPoint(
      e.clientX - r.left,
      e.clientY - r.top,
      r.width,
      r.height,
      canvas.width,
      canvas.height,
      metrics,
    );
  }

  // The modifiers the pointer handlers take, in their order.
  const mods = (e: MouseEvent) =>
    [e.ctrlKey, e.shiftKey, altModifier(e), e.metaKey] as const;

  // { passive: false } is required to preventDefault() a wheel listener. A
  // Control wheel turn is the browser's zoom and is left to it, as
  // InputDecision.hs's browserKeys leaves it the Control zoom keys; a menu,
  // which takes a wheel turn whatever its modifiers, gets none with Control
  // here. A notch of the wheel is 120 in wheelDeltaY in Chromium and Firefox
  // alike, but in deltaY 120 pixels in the one and 6 lines in the other, as
  // measured on Linux.
  let wheel: WheelState = { rest: 0, time: -Infinity };
  canvas.addEventListener(
    "wheel",
    (e) => {
      if (e.ctrlKey) return;
      const { wheelDeltaY } = e as WheelEvent & { wheelDeltaY: number };
      const { turn, state } = wheelTurn(wheel, -wheelDeltaY / 120, e.timeStamp);
      wheel = state;
      const p = pointUnder(e);
      if (turn !== 0 && p) onWheel(p.x, p.y, turn, ...mods(e));
      e.preventDefault();
      e.stopPropagation();
    },
    { passive: false },
  );
  canvas.addEventListener("contextmenu", (e) => {
    // Right-click is delivered via mouseup below, same as Dom.hs.
    e.preventDefault();
    e.stopPropagation();
  });
  canvas.addEventListener("mouseup", (e) => {
    const p = pointUnder(e);
    if (p) onMouseUp(p.x, p.y, e.button, ...mods(e));
    e.preventDefault();
    e.stopPropagation();
  });

  // A press of a mouse button on the screen focuses it and does nothing else of
  // what the browser would do: a middle press starts the autoscroll of a page
  // taller than its window. Nor does the focus scroll the page, as it does in
  // Chromium where part of the screen is out of view, since the release would
  // then land on another cell than the press.
  container.addEventListener("mousedown", (e) => {
    e.preventDefault();
    container.focus({ preventScroll: true });
  });

  // Covers back/forward navigation restored from bfcache -- e.g. entering
  // another address then going back -- which the layOut focus call above can't
  // catch, since bfcache restoration reuses this module's existing state
  // without rerunning any setup code. In principle pageshow also fires on a
  // fresh load, but relying on that turned out unreliable in practice (main()
  // is async and can race ahead of this listener even being registered yet),
  // which is exactly why the layOut call above still exists rather than being
  // replaced by this alone.
  window.addEventListener("pageshow", focusTerminal);

  // Scoped to container, not window, to match Dom.hs's listener being attached
  // to a specific div: keydowns firing while focus is elsewhere on the page
  // (e.g. a banner link) must not reach the game at all -- not just skip
  // preventDefault, but skip onKey too. Tab is a real bound game command (cycle
  // party member, per Content/Input.hs), so without this scoping it would both
  // cycle the party AND move page focus at the same time whenever pressed
  // outside the game area, which is wrong; this scoping fixes that for every
  // key uniformly, not just Tab specifically. Whether the browser keeps a key's
  // default action is decided in Haskell (InputDecision's decideKey), by the
  // handler, before it returns.
  container.addEventListener("keydown", (e) => onKey(e));

  // The engine's allFontsScale, from its startup payload; in a window the
  // canvas is laid out at it from the next frame on.
  function setFontScale(scale: number): void {
    fontScale = scale;
  }

  // Declare the startup payload's fonts and start them loading, each from its
  // file beside the page, fetched once however many faces name it; as each
  // settles, loaded or not, the faces are measured again.
  function setFonts(fonts: OverlayFonts): void {
    fontSpecs = fonts;
    currentFace = null;
    lineBoxes = {};
    letters = {};
    const files = new Map<string, Promise<ArrayBuffer>>();
    for (const face of OVERLAY_FACES) {
      const spec = fonts[face];
      if (!spec) continue;
      let file = files.get(spec.file);
      if (!file) {
        file = fetch(`./${spec.file}`).then((r) => {
          if (!r.ok) throw new Error(`HTTP ${r.status}`);
          return r.arrayBuffer();
        });
        files.set(spec.file, file);
      }
      facesLoading++;
      file
        .then((data) => {
          const fontFace = new FontFace(FACE_FAMILY[face], data);
          document.fonts.add(fontFace);
          return fontFace.load();
        })
        .catch((e: unknown) =>
          console.warn(`[lh] font ${spec.file} failed to load`, e),
        )
        .finally(() => {
          facesLoading--;
          lineBoxes = {};
          letters = {};
          schedulePaint();
        });
    }
  }

  return { submitOverlays, submitFrame, printScreen, setFontScale, setFonts };
}
