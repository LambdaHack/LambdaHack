import { describe, it, expect } from "vitest";
import {
  decodeCell,
  isBright,
  resolveFg,
  glyph,
  styledCell,
  wheelTurn,
  altModifier,
  cellPosition,
  cellMetrics,
  cellRunOps,
  faceBaseline,
  lineBox,
  placeLetters,
  pointerPoint,
  SPACE,
} from "./terminal-core.js";
import {
  BACKLIGHT_FILL,
  COLOR,
  HIGHLIGHT,
  PALETTE,
} from "./generated/palette.js";
import fixtures from "./generated/fixtures.json";
import glyphOffsets from "./generated/glyph-offset.json";

// AttrCharW32 layout (Definition/Color.hs): code = w>>16, fg = (w>>8)&0xFF, bg
// = w&0xFF. Written out here, not imported as encodeCell: it is decodeCell's
// independent oracle in the cases below.
const enc = (code: number, fg: number, bg: number) =>
  (code << 16) | (fg << 8) | bg;

const { Black, Red, Green, White, AltWhite, BrBlack, BrRed, BrWhite } = COLOR;
const {
  HighlightNone: HiNone,
  HighlightBackground: HiBackground,
  HighlightRed: HiRed,
} = HIGHLIGHT;

const AT = 64,
  FLOOR = 0xb7 /* U+00B7 */,
  MIDDOT = 0x22c5; /* U+22C5 */

describe("decodeCell", () => {
  it("splits glyph/fg/bg out of the Word32", () => {
    expect(decodeCell(enc(AT, BrRed, HiBackground))).toEqual({
      code: AT,
      fg: BrRed,
      bg: HiBackground,
    });
  });
  it("reads fg from the second byte and bg from the low byte", () => {
    expect(decodeCell(enc(0x263a, BrWhite, HiRed))).toEqual({
      code: 0x263a,
      fg: BrWhite,
      bg: HiRed,
    });
  });
});

describe("isBright", () => {
  it("is false up to and including BrBlack", () => {
    expect(isBright(White)).toBe(false);
    expect(isBright(AltWhite)).toBe(false);
    expect(isBright(BrBlack)).toBe(false);
  });
  it("is true for BrRed and above", () => {
    expect(isBright(BrRed)).toBe(true);
    expect(isBright(BrWhite)).toBe(true);
  });
});

describe("resolveFg (even-row White -> AltWhite)", () => {
  it("swaps White to AltWhite on even rows", () => {
    expect(resolveFg(White, 0)).toBe(AltWhite);
    expect(resolveFg(White, 2)).toBe(AltWhite);
  });
  it("leaves White unchanged on odd rows", () => {
    expect(resolveFg(White, 1)).toBe(White);
  });
  it("never touches non-White colors", () => {
    expect(resolveFg(BrRed, 0)).toBe(BrRed);
    expect(resolveFg(Green, 2)).toBe(Green);
  });
});

describe("glyph (char substitutions)", () => {
  it("renders a dim floor '·' as the middot '⋅'", () => {
    expect(glyph(FLOOR, White)).toBe(String.fromCodePoint(MIDDOT));
    expect(glyph(FLOOR, BrBlack)).toBe(String.fromCodePoint(MIDDOT));
  });
  it("keeps a bright floor as '·'", () => {
    expect(glyph(FLOOR, BrWhite)).toBe(String.fromCodePoint(FLOOR));
  });
  it("passes ordinary glyphs through", () => {
    expect(glyph(AT, BrRed)).toBe("@");
  });
});

// The fixtures are generated from CellStyle.styleCell by
// test/CellStyleUnitTests.hs: a mismatch means terminal-core.ts drifted from
// CellStyle.hs.
describe("styledCell against CellStyle.styleCell's fixtures", () => {
  it.each(fixtures.cells)("w=$w row=$row", ({ w, row, ...expected }) => {
    expect(styledCell(w, row)).toEqual(expected);
  });
});

describe("cellPosition against punindex's fixtures", () => {
  it.each(fixtures.positions)(
    "i=$i width=$width",
    ({ i, width, ...expected }) => {
      expect(cellPosition(i, width)).toEqual(expected);
    },
  );
});

describe("cellMetrics (the cell from the loaded font, as Sdl.hs takes it)", () => {
  it("makes a 16px-high font a 16-pixel cell with the line box filling it", () => {
    expect(cellMetrics(13, 3)).toEqual({
      boxSize: 16,
      halfSize: 8,
      baseline: 13,
    });
  });
  it("rounds the font's height up, as TTF_FontHeight does", () => {
    expect(cellMetrics(12.2, 3.1)).toEqual({
      boxSize: 16,
      halfSize: 8,
      baseline: 13,
    });
  });
  it("evens an odd height down, cropping the line box's top row", () => {
    expect(cellMetrics(14, 3)).toEqual({
      boxSize: 16,
      halfSize: 8,
      baseline: 13,
    });
  });
  it("is as high as it is told to be, a shorter line box centred in it", () => {
    expect(cellMetrics(19, 3, 24)).toEqual({
      boxSize: 24,
      halfSize: 12,
      baseline: 20,
    });
  });
  it("is never less than two device pixels, however small the font", () => {
    // The map font at a scale of 0.05: a pixel or none.
    for (const height of [0, 1]) {
      expect(cellMetrics(height, 0)).toMatchObject({ boxSize: 2, halfSize: 1 });
    }
    expect(cellMetrics(2, 0)).toMatchObject({ boxSize: 2, halfSize: 1 });
  });
});

describe("faceBaseline (a face's line box centred in the cell, as in Sdl.hs)", () => {
  it("centres a shorter face, its odd row below it", () => {
    expect(faceBaseline(16, 10, 3)).toBe(11);
  });
  it("crops a taller face, its odd row off the top", () => {
    expect(faceBaseline(16, 15, 4)).toBe(13);
  });
  // The rows are generated from OverlayLayout.glyphOffsetY by
  // test/OverlayLayoutUnitTests.hs: a mismatch means that terminal-core.ts
  // drifted from OverlayLayout.hs.
  it.each(glyphOffsets.rows)(
    "puts a line box $glyphHeight high in a cell of $cellHeight" +
      " where SDL2 puts a surface",
    ({ cellHeight, glyphHeight, offsetY }) => {
      // The ascent from the whole of the line box to none of it.
      for (let ascent = 0; ascent <= glyphHeight; ascent++) {
        const descent = glyphHeight - ascent;
        expect(faceBaseline(cellHeight, ascent, descent) - ascent).toBe(
          offsetY,
        );
      }
    },
  );
  it("is the map font's baseline in its own cell", () => {
    const m = cellMetrics(14, 3);
    expect(faceBaseline(m.boxSize, 14, 3)).toBe(m.baseline);
  });
});

// What measureText gave for the shipped faces at MEASURED_PX, Hack's the same
// as DejaVu's, and the rows that SDL_ttf 2.22 puts their baselines on: a size,
// the cell of the map font at the same scale and the row.
describe("lineBox (a face's figures from a large measure)", () => {
  const firefox = (
    fontBoundingBoxAscent: number,
    fontBoundingBoxDescent: number,
    emHeightAscent: number,
    emHeightDescent: number,
  ) => ({
    fontBoundingBoxAscent,
    fontBoundingBoxDescent,
    emHeightAscent,
    emHeightDescent,
  });
  const chromium = (
    fontBoundingBoxAscent: number,
    fontBoundingBoxDescent: number,
  ) => ({ fontBoundingBoxAscent, fontBoundingBoxDescent });
  const faces = [
    {
      face: "DejaVu",
      measures: [firefox(1857, 472, 1594.676, 405.324), chromium(7426, 1887)],
      rows: [
        [13, 16, 13],
        [15, 16, 13],
        [20, 24, 19],
        [26, 32, 25],
        [30, 32, 26],
      ],
    },
    {
      face: "BinarySansPro",
      measures: [firefox(2048, 800, 1438.202, 561.798), chromium(8192, 3200)],
      rows: [
        [16, 16, 13],
        [24, 24, 19],
        [32, 32, 26],
      ],
    },
    {
      face: "BinaryCodePro",
      measures: [firefox(1968, 546, 1565.632, 434.368), chromium(7872, 2184)],
      rows: [
        [14, 16, 13],
        [21, 24, 19],
        [28, 32, 26],
      ],
    },
  ];
  it.each(faces)(
    "puts $face on SDL2's baseline in Firefox and Chromium",
    ({ measures, rows }) => {
      for (const { ascent, descent } of measures.map(lineBox))
        for (const [size, cell, baseline] of rows)
          expect(faceBaseline(cell, ascent * size, descent * size)).toBe(
            baseline,
          );
    },
  );
});

// The letters' figures are those that Firefox and Chromium give, and the widths
// SDL_ttf 2.22's TTF_SizeUTF8 of the same text in the same face and size.
describe("placeLetters (a text on whole pixels, as SDL_ttf lays it out)", () => {
  const letters = (...figures: number[][]) =>
    figures.map(([advance, left, right]) => ({ advance, left, right }));
  it("moves the pen by each advance rounded, to a width that holds the ink", () => {
    // "for" in DejaVu Bold at 13 pixels, whose r ends a pixel past its advance.
    expect(
      placeLetters(letters([5.656, 0, 6], [8.931, 0, 9], [6.411, -1, 7])),
    ).toEqual({ xs: [0, 6, 15], width: 22 });
  });
  it("starts past the left edge a text whose ink reaches left of it", () => {
    // "Their" in DejaVu at 13 pixels, whose T begins a pixel early.
    expect(
      placeLetters(
        letters(
          [7.941, 1, 8],
          [8.239, -1, 8],
          [7.998, 0, 8],
          [3.612, -1, 3],
          [5.345, -1, 6],
        ),
      ),
    ).toEqual({ xs: [1, 9, 17, 25, 29], width: 35 });
  });
  it("rounds to 64ths of a pixel first, as FreeType does", () => {
    // The o of DejaVu Bold at 8 pixels, whose advance is 6 in SDL2.
    const o = [5.496, 0, 6];
    expect(placeLetters(letters(o, o)).xs).toEqual([0, 6]);
  });
  it("gives no letters no width", () => {
    expect(placeLetters([])).toEqual({ xs: [], width: 0 });
  });
});

describe("cellRunOps (the draw ops of a cell run)", () => {
  const m = cellMetrics(13, 3);
  it("fills, writes in the map font and rings each highlighted cell in turn, at its column and row", () => {
    expect(
      cellRunOps(
        {
          col: 2,
          row: 1,
          words: [enc(AT, BrRed, HiNone), enc(AT, Green, HiRed)],
        },
        m,
      ),
    ).toEqual([
      { kind: "fill", x: 32, y: 16, w: 16, h: 16, color: PALETTE[Black] },
      {
        kind: "text",
        x: 32,
        y: 16,
        w: 16,
        h: 16,
        baseline: 13,
        text: "@",
        color: PALETTE[BrRed],
        face: "map",
      },
      { kind: "fill", x: 48, y: 16, w: 16, h: 16, color: PALETTE[Black] },
      {
        kind: "text",
        x: 48,
        y: 16,
        w: 16,
        h: 16,
        baseline: 13,
        text: "@",
        color: PALETTE[Green],
        face: "map",
      },
      { kind: "stroke", x: 48, y: 16, w: 16, h: 16, color: PALETTE[Red] },
    ]);
  });
  it("draws a backlit cell's tint and no ring, and no glyph for a space", () => {
    expect(
      cellRunOps(
        { col: 0, row: 0, words: [enc(SPACE, White, HiBackground)] },
        m,
      ),
    ).toEqual([
      { kind: "fill", x: 0, y: 0, w: 16, h: 16, color: BACKLIGHT_FILL },
    ]);
  });
  it("styles each cell by its row, as styledCell does", () => {
    const [, text] = cellRunOps(
      { col: 0, row: 2, words: [enc(AT, White, HiNone)] },
      m,
    );
    expect(text).toMatchObject({
      kind: "text",
      color: styledCell(enc(AT, White, HiNone), 2).color,
    });
  });
});

describe("pointerPoint (pixels to the engine's point, as Sdl.hs's pointTranslate)", () => {
  const m = cellMetrics(13, 3);
  // An 80x24 screen of 16-pixel cells, rendered at its own size.
  const at = (x: number, y: number) =>
    pointerPoint(x, y, 1280, 384, 1280, 384, m);
  it("gives a cell's left half an even x and its right half an odd one", () => {
    expect(at(10 * 16 + 7, 5 * 16)).toEqual({ x: 20, y: 5 });
    expect(at(10 * 16 + 8, 5 * 16 + 15)).toEqual({ x: 21, y: 5 });
  });
  it("scales by the rendered box, as under a CSS transform or devicePixelRatio", () => {
    expect(pointerPoint(10 * 32 + 16, 5 * 32, 2560, 768, 1280, 384, m)).toEqual(
      { x: 21, y: 5 },
    );
    expect(pointerPoint(10 * 8 + 4, 5 * 8, 640, 192, 1280, 384, m)).toEqual({
      x: 21,
      y: 5,
    });
  });
  it("counts the box's far edges as inside it", () => {
    expect(at(1280, 384)).toEqual({ x: 159, y: 23 });
    expect(at(-1, -1)).toEqual({ x: 0, y: 0 });
  });
});

describe("altModifier (AltGr counts as Alt, as in Sdl.hs and Dom.hs)", () => {
  const ev = (altKey: boolean, altGraph: boolean) => ({
    altKey,
    getModifierState: (k: string) => k === "AltGraph" && altGraph,
  });
  it("is true for a plain Alt chord", () => {
    expect(altModifier(ev(true, false))).toBe(true);
  });
  it("is true for an AltGr-only chord, which reports altKey false", () => {
    expect(altModifier(ev(false, true))).toBe(true);
  });
  it("is false with neither held", () => {
    expect(altModifier(ev(false, false))).toBe(false);
  });
});

describe("wheelTurn (the wheel's movements into the engine's turns)", () => {
  // The turns of movements given in notches, each 10 ms after the one before,
  // or after the time given.
  const turns = (...moves: (number | [number, number])[]) => {
    let state = { rest: 0, time: -Infinity };
    let now = 0;
    return moves.map((m) => {
      const [moved, after] = typeof m === "number" ? [m, 10] : m;
      now += after;
      const r = wheelTurn(state, moved, now);
      state = r.state;
      return r.turn || 0; // for a -0
    });
  };
  it("makes a turn of each whole notch, however fast they come", () => {
    expect(turns(1, 1, 1, -1, -1)).toEqual([1, 1, 1, -1, -1]);
  });
  it("adds small movements up to a turn a notch", () => {
    expect(turns(1, 0.25, 0.25, 0.25, 0.25, 0.25)).toEqual([1, 0, 0, 0, 1, 0]);
    expect(turns(-1, -0.6, -0.6, -0.9)).toEqual([-1, 0, -1, -1]);
  });
  it("starts from nothing where the direction changes", () => {
    expect(turns(1, 0.9, -0.2, 0.9, 0.2)).toEqual([1, 0, 0, 0, 1]);
  });
  it("makes one turn of a movement of several notches, as Sdl.hs one key", () => {
    expect(turns(1, 3, 0.5, 0.5)).toEqual([1, 1, 0, 1]);
  });
  it("makes a turn of any movement after a pause, and no part of the next", () => {
    expect(turns(0.1, [0.1, 201], [0.1, 200], [-0.1, 300], 0.95)).toEqual([
      1, 1, 0, -1, 0,
    ]);
  });
  it("makes nothing of a movement to the side", () => {
    expect(turns(1, 0.9, 0, 0.1)).toEqual([1, 0, 0, 1]);
  });
});
