// Pure arithmetic for the fullscreen toggle: the scale that fits the
// fixed-size cell grid to the viewport with its aspect ratio kept. The page
// resamples the grid by it, where SDL2 loads its fonts at the size that fits
// (calculateFontScale in Fonts.hs); the page's CSS centres the scaled grid. No
// DOM; the wiring is fullscreen.ts.

/**
 * The uniform scale that fits a gridW x gridH box into a viewW x viewH
 * viewport, or 1 for a box not yet sized, as before the first frame sizes the
 * canvas.
 */
export function fitScale(
  gridW: number,
  gridH: number,
  viewW: number,
  viewH: number,
): number {
  if (gridW <= 0 || gridH <= 0) return 1;
  return Math.min(viewW / gridW, viewH / gridH);
}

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
