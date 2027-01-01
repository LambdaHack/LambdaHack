// Fullscreen wiring: a button toggles the page in and out of the Fullscreen
// API, and while it is in, the keyboard is locked to the page. The game's
// canvas is then laid out to fill the viewport by terminal.ts and centred
// by the page's CSS. Page-level only: sfullscreenMode is a startup-time
// SDL choice with no in-game command even natively. Tested under jsdom
// (fullscreen.test.ts) but for what only a browser does.

import { toggleLabel } from "./fullscreen-core.js";

/** Leave fullscreen, if the page is in it. */
export function leaveFullscreen(): void {
  // Null outside fullscreen, and undefined in a browser without the API.
  if (!document.fullscreenElement) return;
  document
    .exitFullscreen()
    .catch((e: unknown) => console.warn("[lh] fullscreen exit failed", e));
}

export function mountFullscreen(
  button: HTMLElement | null,
  screen: HTMLElement,
  chrome: HTMLElement[],
): void {
  // Not enabled in a browser without the API and in an embedding that forbids
  // it, e.g. an iframe without allowfullscreen. The page has the button hidden,
  // so that none is shown that does nothing, as while the game loads.
  if (!button || !document.fullscreenEnabled) return;
  button.hidden = false;

  function active(): boolean {
    return document.fullscreenElement !== null;
  }

  // Fullscreen with the keyboard locked hands the page the Control keys the
  // browser keeps in a window: Firefox (151 on) through the keyboardLock
  // option, which Chromium ignores, and Chromium through navigator.keyboard,
  // which Firefox lacks. Under either lock a held Escape still leaves.
  const keyboard = (
    navigator as Navigator & {
      keyboard?: { lock?: () => Promise<void>; unlock?: () => void };
    }
  ).keyboard;
  async function enter(): Promise<void> {
    const options = { keyboardLock: "browser" } as FullscreenOptions;
    await document.documentElement.requestFullscreen(options);
    await keyboard?.lock?.();
  }

  function sync(): void {
    const on = active();
    // The banner is page chrome; in fullscreen only the game is shown, as SDL2
    // shows only its window. The button is not inside it -- a hidden ancestor
    // would hide it too, and Escape would be the only way out -- and the page's
    // CSS floats it over the letterbox.
    for (const el of chrome) el.hidden = on;
    if (!on) keyboard?.unlock?.();
    button!.textContent = toggleLabel(on);
  }

  button.addEventListener("click", () => {
    // requestFullscreen needs a trusted user gesture: this click is one.
    const p = active() ? document.exitFullscreen() : enter();
    p.catch((e: unknown) => console.warn("[lh] fullscreen toggle failed", e));
    // The click moved focus to the button; keys are read on the screen.
    screen.focus();
  });
  // A click on the letterbox would take the focus off the screen, and the keys
  // with it, the screen being no larger than its grid. In a window it may:
  // there the page around the screen is the browser's.
  document.addEventListener("mousedown", (e) => {
    if (active() && e.target !== button) e.preventDefault();
  });
  // F11 leaves fullscreen, as it does without the lock: Firefox's lock keeps
  // F11 for Firefox, which leaves by itself, but Chromium's hands it to the
  // page and then ignores it, prevented or not. Caught before the game's
  // listener, so the game never sees it.
  document.addEventListener(
    "keydown",
    (e) => {
      if (e.key !== "F11" || !active()) return;
      e.preventDefault();
      e.stopPropagation();
      leaveFullscreen();
    },
    true,
  );
  // Covers the browser's own exit (Escape, F11) as well as our toggle.
  document.addEventListener("fullscreenchange", sync);
  sync();
}
