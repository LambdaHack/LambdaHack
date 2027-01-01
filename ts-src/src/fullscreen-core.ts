// Pure logic of the page's fullscreen: the scale of the fonts at which the grid
// fits the viewport, a font's size at a scale, there as in a window, and the
// toggle's label. No DOM; the wiring is terminal.ts, which lays the canvas out,
// and fullscreen.ts.

/**
 * The largest scale of the map font at which a grid of cols by rows square
 * cells, cellSize pixels at scale 1, fits a viewW x viewH viewport, rounded
 * down to an even cell, and 0 where not even a cell of two pixels fits:
 * Fonts.hs's calculateFontScale, its arithmetic in the same order, pinned to
 * it by the table the test suite writes into generated/font-scale.json. Every
 * argument must be positive.
 */
export function calculateFontScale(
  cols: number,
  rows: number,
  cellSize: number,
  viewW: number,
  viewH: number,
): number {
  const fit = (view: number, cells: number): number => {
    const scale = view / (cells * cellSize);
    return (2 * Math.floor((scale * cellSize) / 2)) / cellSize;
  };
  return Math.min(fit(viewW, cols), fit(viewH, rows));
}

/**
 * A font's size at a scale, in whole pixels, as Fonts.hs's resolveFonts rounds
 * it, a half to the even number, pinned to it by the same table.
 */
export function scaleFontSize(scale: number, size: number): number {
  const exact = scale * size;
  const rounded = Math.round(exact); // a half upwards
  return rounded - exact === 0.5 && rounded % 2 === 1 ? rounded - 1 : rounded;
}

/** The toggle button's label for the current state. */
export function toggleLabel(active: boolean): string {
  return active ? "Exit fullscreen" : "Fullscreen";
}
