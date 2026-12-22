// @vitest-environment jsdom
// The fullscreen wiring in a browser without the Fullscreen API, as jsdom is,
// and under a stand-in for what mountFullscreen reads of it.
import { describe, it, expect, vi, beforeAll, afterEach } from "vitest";
import { leaveFullscreen, mountFullscreen } from "./fullscreen.js";

// What mountFullscreen reads of the page and jsdom lacks.
beforeAll(() => {
  vi.stubGlobal(
    "ResizeObserver",
    class {
      observe() {}
    },
  );
});

// The properties of the Fullscreen API, given to the document for one case.
const api = ["fullscreenElement", "fullscreenEnabled"] as const;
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
