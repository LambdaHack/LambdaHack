import { describe, it, expect } from "vitest";
import { frameTimer, summarize, timingReport } from "./frame-timing-core.js";

describe("frameTimer (submitFrame and paint timestamps to samples)", () => {
  it("takes a sample per paint, from its submission", () => {
    const t = frameTimer();
    t.submitted(10);
    t.painted(12.5);
    t.submitted(20);
    t.painted(21);
    expect(t.samples).toEqual([2.5, 1]);
  });
  it("times a paint from the submission it paints, the last", () => {
    const t = frameTimer();
    t.submitted(10);
    t.submitted(15);
    t.painted(16);
    expect(t.samples).toEqual([1]);
  });
  it("takes no sample for a paint no submission waits for", () => {
    const t = frameTimer();
    t.painted(5);
    t.submitted(10);
    t.painted(11);
    t.painted(30);
    expect(t.samples).toEqual([1]);
  });
});

describe("summarize (count, mean and p95 of the samples)", () => {
  it("is null over no sample", () => {
    expect(summarize([])).toBeNull();
  });
  it("takes one sample for all three", () => {
    expect(summarize([4])).toEqual({ count: 1, mean: 4, p95: 4 });
  });
  it("takes the nearest-rank p95, whatever the samples' order", () => {
    // Twenty samples 1..20, shuffled: rank ceil(0.95 * 20) = 19.
    const xs = [7, 20, 3, 15, 1, 19, 11, 5, 9, 13, 2, 18, 6, 14, 4, 17, 8, 12];
    const s = summarize([...xs, 16, 10]);
    expect(s).toEqual({ count: 20, mean: 10.5, p95: 19 });
  });
  it("rounds the rank up between two samples", () => {
    // Twenty-one samples: rank ceil(19.95) = 20, not the maximum.
    const xs = Array.from({ length: 21 }, (_, i) => i + 1);
    expect(summarize(xs)?.p95).toBe(20);
  });
});

describe("timingReport", () => {
  it("says the three, in milliseconds to two places", () => {
    expect(timingReport({ count: 2905, mean: 0.7512, p95: 3 })).toBe(
      "frame timing, submitFrame to paint: count 2905, mean 0.75ms," +
        " p95 3.00ms",
    );
  });
  it("says that no frame was painted", () => {
    expect(timingReport(null)).toBe("frame timing: no frame was painted");
  });
});
