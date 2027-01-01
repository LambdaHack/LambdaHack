import { describe, it, expect } from "vitest";
import {
  calculateFontScale,
  scaleFontSize,
  toggleLabel,
} from "./fullscreen-core.js";
import fontScale from "./generated/font-scale.json";

// The rows are generated from Fonts.hs's calculateFontScale and resolveFonts by
// test/FontsUnitTests.hs: a mismatch means fullscreen-core.ts drifted from
// Fonts.hs.
describe("calculateFontScale against that of Fonts.hs", () => {
  it.each(fontScale.fits)(
    "$cols x $rows cells of $cellSize in $width x $height",
    (row) => {
      expect(
        calculateFontScale(
          row.cols,
          row.rows,
          row.cellSize,
          row.width,
          row.height,
        ),
      ).toBe(row.scale);
    },
  );
});

describe("scaleFontSize against the rounding of resolveFonts", () => {
  it.each(fontScale.sizes)("size $size at scale $scale", (row) => {
    expect(scaleFontSize(row.scale, row.size)).toBe(row.scaled);
  });
});

describe("toggleLabel", () => {
  it("offers the opposite of the current state", () => {
    expect(toggleLabel(false)).toBe("Fullscreen");
    expect(toggleLabel(true)).toBe("Exit fullscreen");
  });
});
