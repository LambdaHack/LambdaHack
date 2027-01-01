// @vitest-environment jsdom
// The fullscreen wiring in a browser without the Fullscreen API, as jsdom is,
// and under a stand-in for what mountFullscreen reads of it.
import { describe, it, expect, vi, afterEach } from "vitest";
import { leaveFullscreen, mountFullscreen } from "./fullscreen.js";

// The properties of the Fullscreen API, given to the document for one case.
const api = [
  "fullscreenElement",
  "fullscreenEnabled",
  "exitFullscreen",
] as const;
const give = (values: Partial<Record<(typeof api)[number], unknown>>) => {
  for (const [name, value] of Object.entries(values)) {
    Object.defineProperty(document, name, { value, configurable: true });
  }
};
// A page mounts its button once, and here each case is a page of its own.
const listen = vi.spyOn(document, "addEventListener");
afterEach(() => {
  for (const name of api) Reflect.deleteProperty(document, name);
  for (const args of listen.mock.calls) document.removeEventListener(...args);
  listen.mockClear();
  vi.useRealTimers();
});

const press = (target: Element) => {
  const e = new MouseEvent("mousedown", { bubbles: true, cancelable: true });
  target.dispatchEvent(e);
  return e.defaultPrevented;
};

// The page's elements: the button, the screen and one beside them.
function page() {
  document.body.innerHTML =
    '<button id="b"></button><div id="s" tabindex="0"></div><p id="p"></p>';
  const at = (id: string) => document.getElementById(id)!;
  return { button: at("b"), screen: at("s"), beside: at("p") };
}

describe("leaveFullscreen", () => {
  it("does nothing in a browser without the Fullscreen API", () => {
    expect(document.fullscreenElement).toBeUndefined();
    expect(leaveFullscreen).not.toThrow();
  });
});

describe("the button, hidden by the page until the game has loaded", () => {
  it("is shown where the browser has fullscreen and allows it", () => {
    const { button, screen } = page();
    button.hidden = true;
    mountFullscreen(button, screen, []);
    expect(button.hidden).toBe(true);
    give({ fullscreenElement: null, fullscreenEnabled: false });
    mountFullscreen(button, screen, []);
    expect(button.hidden).toBe(true);
    give({ fullscreenEnabled: true });
    mountFullscreen(button, screen, []);
    expect(button.hidden).toBe(false);
  });
});

describe("a press of the mouse", () => {
  it("in fullscreen moves the focus only onto the button", () => {
    const { button, screen, beside } = page();
    give({ fullscreenElement: null, fullscreenEnabled: true });
    mountFullscreen(button, screen, []);
    expect(press(beside)).toBe(false);
    give({ fullscreenElement: document.documentElement });
    expect(press(beside)).toBe(true);
    expect(press(document.documentElement)).toBe(true);
    expect(press(button)).toBe(false);
  });
});

describe("Escape in fullscreen", () => {
  const key = (type: string, repeat = false) =>
    document
      .getElementById("s")!
      .dispatchEvent(
        new KeyboardEvent(type, { key: "Escape", repeat, bubbles: true }),
      );
  // A page in fullscreen, its game keeping each key, and what leaves it.
  function entered() {
    vi.useFakeTimers();
    const { button, screen } = page();
    const exitFullscreen = vi.fn(() => Promise.resolve());
    const fullscreenElement = document.documentElement;
    give({ fullscreenElement, fullscreenEnabled: true, exitFullscreen });
    mountFullscreen(button, screen, []);
    screen.addEventListener("keydown", (e) => e.stopPropagation());
    return exitFullscreen;
  }

  // The events of a held key from its first repeat on, each 30 ms: none where
  // the key does not repeat, repeats, or the key let go and pressed again.
  const repeats: [string, () => void][] = [
    ["not at all", () => {}],
    ["as repeats", () => key("keydown", true)],
    ["as presses", () => (key("keyup"), key("keydown"))],
  ];
  it.each(repeats)("held leaves it, the key repeating %s", (_, repeat) => {
    const exit = entered();
    key("keydown");
    vi.advanceTimersByTime(500);
    for (let t = 500; t < 1970; t += 30) {
      repeat();
      vi.advanceTimersByTime(30);
    }
    expect(exit).not.toHaveBeenCalled();
    vi.advanceTimersByTime(30);
    expect(exit).toHaveBeenCalledTimes(1);
  });

  it("pressed again and again stays in it", () => {
    const exit = entered();
    for (let t = 0; t < 5000; t += 200) {
      key("keydown");
      vi.advanceTimersByTime(50);
      key("keyup");
      vi.advanceTimersByTime(150);
    }
    expect(exit).not.toHaveBeenCalled();
  });

  it("let go sooner stays in it, as where the window loses the focus", () => {
    const exit = entered();
    for (const release of [
      () => key("keyup"),
      () => window.dispatchEvent(new Event("blur")),
    ]) {
      key("keydown");
      vi.advanceTimersByTime(1500);
      release();
      vi.advanceTimersByTime(5000);
    }
    expect(exit).not.toHaveBeenCalled();
  });
});
