// @vitest-environment jsdom
// When terminal.ts paints: what holds a frame back and what repaints one, and
// the size it lays the canvas and the fonts out at, over stand-ins for the
// canvas's context, the fonts, the animation frames and fullscreen. What a
// frame draws is terminal-core's and overlay-core's.
import { describe, it, expect, vi, beforeEach, afterEach } from "vitest";
import { mountTerminal } from "./terminal.js";
import overlayWire from "./generated/overlay-wire.json";

const { words: OVERLAYS, width: W } = overlayWire.cases.find(
  (c) => c.name === "all three",
)!;
const H = 3;

let fills = 0;
// The faces texts were drawn in, and the size in pixels each was last drawn at
// and the row of the baseline.
let faces: string[] = [];
let sizes: Record<string, number> = {};
let baselines: Record<string, number> = {};
// The texts drawn in a proportional face, each with its x.
let proportional: [string, number][] = [];
// Every face's line box is as high as the font is large, but for a pixel that
// rounding takes, as in a zoomed Firefox, from a size that 16 doesn't divide,
// and every letter six tenths as wide.
const ctx = {
  font: "",
  textAlign: "",
  measureText: (text: string) => {
    const size = parseFloat(ctx.font);
    const width = 0.6 * size * text.length;
    const left = ctx.textAlign === "left" ? 0 : width / 2;
    return {
      fontBoundingBoxAscent: Math.floor((13 * size) / 16),
      fontBoundingBoxDescent: Math.floor((3 * size) / 16),
      width,
      actualBoundingBoxLeft: left,
      actualBoundingBoxRight: width - left,
    };
  },
  fillRect: () => void fills++,
  fillText: (text: string, x: number, y: number) => {
    const [, face] = /lambdaHack(\w+)/.exec(ctx.font)!;
    faces.push(face);
    sizes[face] = parseFloat(ctx.font);
    baselines[face] = y;
    if (face.startsWith("Prop")) proportional.push([text, x]);
  },
  strokeRect() {},
  save: () => void saved.push([ctx.font, ctx.textAlign]),
  restore: () => void ([ctx.font, ctx.textAlign] = saved.pop()!),
  beginPath() {},
  rect() {},
  clip() {},
};
const saved: [string, string][] = [];
let frames: FrameRequestCallback[] = [];
const animate = () => {
  for (const f of frames.splice(0)) f(0);
};
// Lets every settled promise's callbacks run.
const settle = () => new Promise((ok) => setTimeout(ok));

beforeEach(() => {
  [fills, faces, sizes, baselines, frames] = [0, [], {}, {}, []];
  proportional = [];
  vi.spyOn(HTMLCanvasElement.prototype, "getContext").mockReturnValue(
    ctx as unknown as CanvasRenderingContext2D,
  );
  Object.defineProperty(document, "fonts", {
    value: { load: () => Promise.resolve([]), add() {} },
    configurable: true,
  });
  window.matchMedia = () =>
    ({ addEventListener() {} }) as unknown as MediaQueryList;
  vi.stubGlobal("requestAnimationFrame", (f: FrameRequestCallback) =>
    frames.push(f),
  );
  vi.stubGlobal(
    "FontFace",
    class {
      load = () => Promise.resolve(this);
    },
  );
});

// A page has one terminal, and here each case is a page of its own.
const targets: EventTarget[] = [document, window];
const listens = targets.map((t) => vi.spyOn(t, "addEventListener"));
afterEach(() => {
  targets.forEach((target, i) => {
    for (const args of listens[i].mock.calls)
      target.removeEventListener(...args);
    listens[i].mockClear();
  });
  Reflect.deleteProperty(document, "fullscreenElement");
  vi.unstubAllGlobals();
});

async function mount() {
  const container = document.createElement("div");
  document.body.appendChild(container);
  // A blank frame, and after it an overlaid frame's overlays.
  const cells = 4 * W * H;
  const memory = {
    buffer: new ArrayBuffer(cells + 4 * OVERLAYS.length),
  } as WebAssembly.Memory;
  new Uint32Array(memory.buffer).set(OVERLAYS, W * H);
  const term = mountTerminal(
    container,
    () => memory,
    vi.fn(),
    vi.fn(),
    vi.fn(),
  );
  const submit = (overlaid: boolean) => {
    if (overlaid) term.submitOverlays(cells, OVERLAYS.length, W);
    term.submitFrame(0, W, H);
  };
  await settle();
  return { canvas: container.querySelector("canvas")!, term, submit };
}

describe("a frame with overlays while their fonts load", () => {
  it("waits for them also where it replaces a frame about to be painted", async () => {
    let arrive = (_: unknown) => {};
    vi.stubGlobal("fetch", () => new Promise((ok) => (arrive = ok)));
    const { term, submit } = await mount();
    term.setFonts({ propRegular: { file: "p.woff", size: 16 } });
    submit(false);
    expect(frames).toHaveLength(1);
    submit(true);
    animate();
    expect(faces).toEqual([]);
    arrive({ ok: true, arrayBuffer: () => new ArrayBuffer(0) });
    await settle();
    animate();
    expect(faces).toContain("PropRegular");
  });
});

describe("the canvas's context, lost to the browser and restored", () => {
  it("gets the last frame whole again, and its state", async () => {
    const { canvas, submit } = await mount();
    submit(true);
    animate();
    const whole = { fills, faces };
    expect(fills).toBeGreaterThanOrEqual(W * H);
    // An unchanged frame repaints only the cells under the overlays.
    [fills, faces] = [0, []];
    submit(true);
    animate();
    expect(fills).toBeLessThan(whole.fills);
    [fills, faces] = [0, []];
    ctx.font = "10px sans-serif";
    canvas.dispatchEvent(new Event("contextrestored"));
    animate();
    expect({ fills, faces }).toEqual(whole);
  });
});

describe("the size of the canvas and the fonts", () => {
  const PROP = { propRegular: { file: "p.woff", size: 13 } };
  // A terminal with the font above loaded, showing a frame that draws in it.
  async function play(scale: number) {
    vi.stubGlobal("fetch", () =>
      Promise.resolve({ ok: true, arrayBuffer: () => new ArrayBuffer(0) }),
    );
    const { canvas, term, submit } = await mount();
    term.setFontScale(scale);
    term.setFonts(PROP);
    await settle();
    submit(true);
    animate();
    // The canvas's size and the size CSS shows it at, and the fonts'.
    return () => {
      const { width, height, style } = canvas;
      const { Font: map, PropRegular: prop } = sizes;
      const css = [style.width, style.height].map(parseFloat);
      return { canvas: [width, height], css, map, prop };
    };
  }
  // Gives the document a fullscreen element as large as a viewport of the size
  // given, in CSS pixels, or none, and says so by an event.
  const fullscreen = (
    width?: number,
    height?: number,
    [target, event]: [EventTarget, string] = [document, "fullscreenchange"],
  ) => {
    const box = { getBoundingClientRect: () => ({ width, height }) };
    Object.defineProperty(document, "fullscreenElement", {
      value: width === undefined ? null : box,
      configurable: true,
    });
    target.dispatchEvent(new Event(event));
    animate();
  };
  // The size of W by H cells.
  const grid = (cell: number) => [W * cell, H * cell];

  it("in a window follows allFontsScale, rounded as SDL2's, in CSS pixels", async () => {
    vi.stubGlobal("devicePixelRatio", 2);
    const size = await play(1.5);
    // 13 * 1.5 is 19.5, of which the even neighbour is 20.
    expect(size()).toEqual({
      canvas: grid(48),
      css: grid(24),
      map: 48,
      prop: 40,
    });
  });
  it("puts an overlay's text on a baseline measured at a large size", async () => {
    // A line box of 20 rows in a cell of 22, its ascent of 16.25 rounded up.
    // Measured at the 20 pixels it is drawn at, the ascent comes out as 16, and
    // the baseline a row higher.
    await play(1.5);
    expect(baselines.PropRegular).toBe(18);
  });
  it("puts each letter of proportional text on a whole pixel", async () => {
    // At 13 pixels a letter is 7.8 wide, which comes to 8, and the line starts
    // at half-cell 2 of 8 pixels.
    await play(1);
    expect(proportional.slice(0, 2)).toEqual([
      ["h", 16],
      ["\xe9", 24],
    ]);
  });
  it("in fullscreen is the largest that fits, in whole device pixels", async () => {
    const size = await play(1);
    const first = size();
    expect(first).toEqual({
      canvas: grid(16),
      css: grid(16),
      map: 16,
      prop: 13,
    });
    fullscreen(W * 25, H * 30);
    expect(size()).toEqual({
      canvas: grid(24),
      css: grid(24),
      map: 24,
      prop: 20,
    });
    fullscreen();
    expect(size()).toEqual(first);
    // A viewport that is a whole number of device pixels and not of CSS ones.
    vi.stubGlobal("devicePixelRatio", 3);
    fullscreen((W * 22) / 3, (H * 22) / 3);
    expect(size()).toEqual({
      canvas: grid(22),
      css: grid(22).map((n) => n / 3),
      map: 22,
      prop: 18,
    });
  });
  it("in fullscreen fits where allFontsScale is the fit's scale too", async () => {
    // The font's 23 pixels give a cell of 22 in a window, where 24 fit.
    const size = await play(1.5);
    expect(size().canvas).toEqual(grid(22));
    fullscreen(W * 24, H * 24);
    expect(size().canvas).toEqual(grid(24));
    fullscreen();
    expect(size().canvas).toEqual(grid(22));
  });
  it("in fullscreen entered before the first frame waits for its grid", async () => {
    const { canvas, submit } = await mount();
    fullscreen(W * 24, H * 24);
    expect(canvas.width).toBe(0);
    submit(false);
    animate();
    expect([canvas.width, canvas.height]).toEqual(grid(24));
  });
  it("in fullscreen follows the viewport", async () => {
    const size = await play(1);
    fullscreen(W * 24, H * 24);
    expect(size().canvas).toEqual(grid(24));
    fullscreen(W * 9, H * 9, [window, "resize"]);
    expect(size().canvas).toEqual(grid(8));
  });
});
