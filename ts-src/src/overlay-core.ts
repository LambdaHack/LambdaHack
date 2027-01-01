// The browser's half of OverlayLayout.hs's overlay layout: the proportional
// pen, which places each chunk of a proportional line by the width the renderer
// measured, re-implemented here and pinned to the Haskell by the branch table
// the test suite writes into generated/prop-fit.json, and the draw ops of a
// frame's three overlays, through terminal-core's draw-op core, as Sdl.hs draws
// them, with the map cells they cover. No DOM, no canvas: widths and the places
// of letters come in as numbers.

import { COLOR, HIGHLIGHT } from "./generated/palette.js";
import {
  cellRunOps,
  decodeCell,
  encodeCell,
  fgColor,
  resolveFg,
  SPACE,
  type CellMetrics,
  type CellRun,
  type DrawOp,
  type Face,
  type PlacedText,
} from "./terminal-core.js";

const DOLLAR = 0x24;

/**
 * A frame's overlays, decoded: OverlayLayout.hs's FrameLayout, its fields in
 * draw order, the section a cell run is in being its layer.
 */
export interface FrameLayout {
  prop: PropLine[];
  square: CellRun[];
  mono: CellRun[];
}

/** One proportional line, OverlayLayout.hs's PropLine. */
export interface PropLine {
  startX: number; // the PointUI x, in half-cells
  row: number;
  chunks: PropChunk[];
}

/**
 * One same-colour run of a proportional line, OverlayLayout.hs's PropChunk,
 * with its face and whether its text is all white space, which the Haskell
 * derives, given.
 */
export interface PropChunk {
  face: "propRegular" | "propBold";
  color: number; // Color index, after the even-row recolour
  allSpace: boolean;
  text: string;
}

/** A frame with no overlays. */
export const NO_OVERLAYS: FrameLayout = { prop: [], square: [], mono: [] };

// The faces a chunk's face word indexes, by OverlayLayout.hs's PropFont.
const PROP_FACES: readonly PropChunk["face"][] = ["propRegular", "propBold"];

/**
 * A frame's overlays, decoded from the words OverlayLayout.hs's
 * encodeFrameLayout writes, its haddock giving their order, and laid out for a
 * screen laidOutFor squares wide, which must be the width of the frame they go
 * with, frameWidth: the Haskell filtered the lines against the one and the pen
 * clamps against the other. Throws where they differ, on words too few or too
 * many, and on a face or an all-space word neither 0 nor 1.
 */
export function decodeFrameLayout(
  words: ArrayLike<number>,
  laidOutFor: number,
  frameWidth: number,
): FrameLayout {
  const fail = (what: string): never => {
    throw new Error(`decodeFrameLayout: ${what}`);
  };
  if (laidOutFor !== frameWidth)
    fail(`overlays laid out for ${laidOutFor} squares, a frame ${frameWidth}`);
  let i = 0;
  const next = (): number =>
    i < words.length ? words[i++] : fail(`no word ${i} of ${words.length}`);
  // A word that indexes values, as it must.
  const oneOf = <T>(values: readonly T[]): T => {
    const w = next();
    return w < values.length ? values[w] : fail(`word ${i - 1} is ${w}`);
  };
  const times = <T>(n: number, item: () => T): T[] =>
    Array.from({ length: n }, () => item());
  const propChunk = (): PropChunk => {
    const face = oneOf(PROP_FACES);
    const color = next();
    const allSpace = oneOf([false, true]);
    const text = String.fromCodePoint(...times(next(), next));
    return { face, color, allSpace, text };
  };
  const propLine = (): PropLine => {
    const startX = next();
    const row = next();
    return { startX, row, chunks: times(next(), propChunk) };
  };
  const cellRun = (): CellRun => {
    const row = next();
    const col = next();
    return { col, row, words: times(next(), next) };
  };
  const nProp = next();
  const nSquare = next();
  const nMono = next();
  const layout = {
    prop: times(nProp, propLine),
    square: times(nSquare, cellRun),
    mono: times(nMono, cellRun),
  };
  if (i !== words.length) fail(`${words.length - i} words past the overlays`);
  return layout;
}

/**
 * Cell metrics in device pixels, OverlayLayout.hs's LayoutMetrics: halfSize
 * is one PointUI step and the mono pitch, the painter's own, and width the
 * screen's width in squares, the frame's.
 */
export interface LayoutMetrics {
  halfSize: number;
  width: number;
}

/** OverlayLayout.hs's mkLayoutMetrics, its assertion thrown. */
export function layoutMetrics(halfSize: number, width: number): LayoutMetrics {
  if (!(halfSize > 0 && width > 1))
    throw new Error(`layoutMetrics: halfSize ${halfSize}, width ${width}`);
  return { halfSize, width };
}

/** One square cell: the square pitch and the row height of every layer. */
export function boxSize(lm: LayoutMetrics): number {
  return 2 * lm.halfSize;
}

/** The pen of one proportional line, in device pixels. */
export interface PropCursor {
  xPx: number;
  row: number;
}

/** The pen at the start of a line, given in PointUI half-cells. */
export function startPropLine(
  lm: LayoutMetrics,
  startX: number,
  row: number,
): PropCursor {
  return { xPx: startX * lm.halfSize, row };
}

/**
 * Whether the pen has reached the last column, in which case this chunk
 * and every later chunk of the line are dropped. Asked before the chunk is
 * measured.
 */
export function propCutoff(lm: LayoutMetrics, cur: PropCursor): boolean {
  return cur.xPx >= (lm.width - 1) * boxSize(lm);
}

/** Where a measured chunk goes, and how much of it. */
export interface PropFit {
  x: number; // device x to draw at
  widthPx: number; // device width to draw and to clip to
  marker: CellRun | null; // the trimmed-line marker, to draw after the chunk
  next: PropCursor;
}

/**
 * Place one chunk, given whether its text is all white space and its natural
 * width, that of its letters as placeLetters has it: OverlayLayout.hs's
 * propFit, its precondition, that propCutoff is false, thrown. A chunk that
 * fits is drawn whole; one that overruns the screen is cut, an all-space chunk
 * at the screen's edge and any other one cell short of it, which takes the
 * trimmed-line marker.
 */
export function propFit(
  lm: LayoutMetrics,
  cur: PropCursor,
  allSpace: boolean,
  widthRaw: number,
): PropFit {
  if (propCutoff(lm, cur) || widthRaw < 0)
    throw new Error(`propFit: pen at ${cur.xPx}, width ${widthRaw}`);
  const box = boxSize(lm);
  const remaining = lm.width * box - cur.xPx;
  const width =
    widthRaw <= remaining ? widthRaw : allSpace ? remaining : remaining - box;
  const trimmed = width !== widthRaw && !allSpace;
  return {
    x: cur.xPx,
    widthPx: width,
    marker: trimmed ? trimmedMarkerRun(lm, cur.row) : null,
    next: { xPx: cur.xPx + width, row: cur.row },
  };
}

/**
 * OverlayLayout.hs's trimmedMarkerRun: Color.hs's trimmedLineAttrW32, a BrBlack
 * '$', in the row's last square column, as a square-layer run.
 */
export function trimmedMarkerRun(lm: LayoutMetrics, row: number): CellRun {
  return {
    col: lm.width - 1,
    row,
    words: [encodeCell(DOLLAR, COLOR.BrBlack, HIGHLIGHT.HighlightNone)],
  };
}

/**
 * The draw ops of a frame's overlays over a screen width squares wide, in
 * cells of m, in OverlayLayout.hs's draw order and as Sdl.hs draws them: each
 * proportional chunk on black, placed and cut by propFit at the width place
 * gives it, its letters where place puts them, and followed by the trimmed-line
 * marker where propFit raises it; each square run's cells as the map's; and
 * each mono run's cells as monoRunOps draws them. baseline gives a face's
 * baseline below a cell's top. Neither function is called for a frame with no
 * overlays, nor place for a chunk past the cutoff.
 */
export function overlayOps(
  layout: FrameLayout,
  width: number,
  m: CellMetrics,
  baseline: (face: Face) => number,
  place: (face: Face, text: string) => PlacedText,
): DrawOp[] {
  const lm = layoutMetrics(m.halfSize, width);
  const ops: DrawOp[] = [];
  for (const line of layout.prop) {
    const y = line.row * m.boxSize;
    let cur = startPropLine(lm, line.startX, line.row);
    for (const chunk of line.chunks) {
      if (propCutoff(lm, cur)) break;
      const { xs, width: widthRaw } = place(chunk.face, chunk.text);
      const fit = propFit(lm, cur, chunk.allSpace, widthRaw);
      const box = { x: fit.x, y, w: fit.widthPx, h: m.boxSize };
      ops.push({ kind: "fill", ...box, color: fgColor(COLOR.Black) });
      ops.push({
        kind: "letters",
        ...box,
        baseline: baseline(chunk.face),
        text: chunk.text,
        xs,
        color: fgColor(chunk.color),
        face: chunk.face,
      });
      if (fit.marker) ops.push(...cellRunOps(fit.marker, m));
      cur = fit.next;
    }
  }
  for (const run of layout.square) ops.push(...cellRunOps(run, m));
  for (const run of layout.mono) ops.push(...monoRunOps(run, m, baseline));
  return ops;
}

// A mono run's draw ops, as Sdl.hs's setMonoChar draws its cells, which carry
// no highlight: a glyph per half cell in the mono face, its colour recoloured
// for the row and its character not substituted, on black and with no ring, a
// space drawing no glyph.
function monoRunOps(
  run: CellRun,
  m: CellMetrics,
  baseline: (face: Face) => number,
): DrawOp[] {
  const ops: DrawOp[] = [];
  const y = run.row * m.boxSize;
  for (let k = 0; k < run.words.length; k++) {
    const x = (run.col + k) * m.halfSize;
    const box = { x, y, w: m.halfSize, h: m.boxSize };
    const { code, fg } = decodeCell(run.words[k]);
    ops.push({ kind: "fill", ...box, color: fgColor(COLOR.Black) });
    if (code !== SPACE) {
      ops.push({
        kind: "text",
        ...box,
        baseline: baseline("mono"),
        text: String.fromCodePoint(code),
        color: fgColor(resolveFg(fg, run.row)),
        face: "mono",
      });
    }
  }
  return ops;
}

/**
 * The cells of a screen cols by rows cells of m that the fills among ops cover,
 * as frame indices, once each and in no particular order: those the next frame
 * repaints from its map before drawing its own overlays. Every other op is
 * skipped, overlayOps laying each on a fill's rectangle, which its test pins.
 */
export function overlaidCells(
  ops: DrawOp[],
  m: CellMetrics,
  cols: number,
  rows: number,
): number[] {
  const seen = new Uint8Array(cols * rows);
  const cells: number[] = [];
  for (const op of ops) {
    if (op.kind !== "fill") continue;
    const { x, y, w, h } = op;
    const colEnd = Math.min(cols, Math.ceil((x + w) / m.boxSize));
    const rowEnd = Math.min(rows, Math.ceil((y + h) / m.boxSize));
    for (let row = Math.max(0, Math.floor(y / m.boxSize)); row < rowEnd; row++)
      for (
        let col = Math.max(0, Math.floor(x / m.boxSize));
        col < colEnd;
        col++
      ) {
        const i = row * cols + col;
        if (seen[i] === 0) {
          seen[i] = 1;
          cells.push(i);
        }
      }
  }
  return cells;
}
