// @vitest-environment jsdom
// When terminal.ts paints: what holds a frame back and what repaints one, over
// stand-ins for the canvas's context, the fonts and the animation frames. What
// a frame draws is terminal-core's and overlay-core's.
import { describe, it, expect, vi, beforeEach } from "vitest";
import { mountTerminal } from "./terminal.js";
import overlayWire from "./generated/overlay-wire.json";

const { words: OVERLAYS, width: W } = overlayWire.cases.find(
  (c) => c.name === "all three",
)!;
const H = 3;

let fills = 0;
// The faces texts were drawn in.
let faces: string[] = [];
const ctx = {
  font: "",
  measureText: () => ({
    fontBoundingBoxAscent: 13,
    fontBoundingBoxDescent: 3,
    width: 8,
  }),
  fillRect: () => void fills++,
  fillText: () => void faces.push(/lambdaHack\w+/.exec(ctx.font)![0]),
  strokeRect() {},
  save() {},
  restore() {},
  beginPath() {},
  rect() {},
  clip() {},
};
let frames: FrameRequestCallback[] = [];
const animate = () => {
  for (const f of frames.splice(0)) f(0);
};
// Lets every settled promise's callbacks run.
const settle = () => new Promise((ok) => setTimeout(ok));

beforeEach(() => {
  [fills, faces, frames] = [0, [], []];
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
    expect(faces).toContain("lambdaHackPropRegular");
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
