// The frame timings of the ?benchmark mode: each painted frame's time from its
// submitFrame to the end of its paint in the requestAnimationFrame callback,
// summarized as count, mean and 95th percentile when the game ends. Pure:
// terminal.ts takes the two timestamps, performance.now() at each end, and
// loader.ts reports the summary.

/** The samples taken so far, and the submission waiting for its paint. */
export interface FrameTimer {
  /**
   * A frame submitted at `t`. A later submission before the paint replaces it,
   * as its frame replaces the frame to be painted.
   */
  submitted(t: number): void;
  /**
   * A paint ended at `t`: a sample where a submission waits for it, and nothing
   * where none does, as when the last frame is painted again.
   */
  painted(t: number): void;
  /** The samples, in milliseconds, in the order of their paints. */
  readonly samples: readonly number[];
}

export function frameTimer(): FrameTimer {
  const samples: number[] = [];
  let pending: number | null = null;
  return {
    samples,
    submitted(t) {
      pending = t;
    },
    painted(t) {
      if (pending === null) return;
      samples.push(t - pending);
      pending = null;
    },
  };
}

/** What is reported: the number of samples, their mean and their p95. */
export interface FrameTimingSummary {
  count: number;
  mean: number;
  p95: number;
}

/**
 * The summary of the samples, null where there are none. The p95 is the
 * nearest-rank one, the sample at 1-based rank ceil(0.95 * count) in ascending
 * order, as the throwaway probe of the record's frame-timing baselines takes
 * it, so that the two compare.
 */
export function summarize(
  samples: readonly number[],
): FrameTimingSummary | null {
  const count = samples.length;
  if (count === 0) return null;
  const sorted = [...samples].sort((a, b) => a - b);
  let sum = 0;
  for (const s of samples) sum += s;
  return {
    count,
    mean: sum / count,
    p95: sorted[Math.ceil((95 * count) / 100) - 1],
  };
}

/** The console line reporting a summary. */
export function timingReport(s: FrameTimingSummary | null): string {
  if (s === null) return "frame timing: no frame was painted";
  return (
    `frame timing, submitFrame to paint: count ${s.count},` +
    ` mean ${s.mean.toFixed(2)}ms, p95 ${s.p95.toFixed(2)}ms`
  );
}
