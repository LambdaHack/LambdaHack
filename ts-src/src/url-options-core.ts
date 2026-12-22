// The URL-parameter options: the page's query string translated into the argv
// lhStart's options parser reads, so that an address-bar parameter sets in the
// browser what a command-line option sets natively. Only the allowlisted keys
// pass, each as its option's --key=value word, so no value can become an option
// of its own; a value is checked here only to be ASCII, the engine's parser
// rejecting what it cannot read. One more key, ?benchmark, takes no value and
// passes a whole game's options. No DOM; the wiring is loader.ts.

/**
 * The query keys taken, each with the engine option it sets. A pasted link
 * must not carry a soft-brick, so no debug option is here, and each addition
 * comes with its recorded reason (docs/wasm-frontend-unified-plan.md, R4).
 */
export const URL_OPTIONS: ReadonlyMap<string, string> = new Map([
  ["fontset", "--fontset"],
  ["allFontsScale", "--allFontsScale"],
]);

/**
 * The query key of the benchmark mode, and the argv words it passes: the
 * Makefile's benchFrontendCrawl game, flag for flag, an AI-vs-AI crawl on fixed
 * seeds, ended after its frames and not saved, played here in the browser's
 * frontend (docs/wasm-frontend-unified-plan.md, R5).
 */
export const BENCHMARK_KEY = "benchmark";
export const BENCHMARK_ARGS: readonly string[] = [
  "--dbgMsgSer",
  "--logPriority",
  "4",
  "--newGame",
  "1",
  "--noAnim",
  "--maxFps",
  "100000",
  "--benchmark",
  "--benchMessages",
  "--stopAfterFrames",
  "7000",
  "--automateAll",
  "--keepAutomated",
  "--gameMode",
  "crawl",
  "--setDungeonRng",
  "SMGen 123 123",
  "--setMainRng",
  "SMGen 123 125",
];

/** A query string translated: what the loader passes and what it says. */
export interface UrlOptions {
  /**
   * The argv words after the program name: the allowlist's, in its order, then
   * the benchmark mode's.
   */
  args: string[];
  /** The parameters taken, `?key=value` or `?benchmark`, to name if refused. */
  params: string[];
  /** One line per ignored key or value and per key given more than once. */
  warnings: string[];
  /** Whether the benchmark mode is on, whose frame timings are reported. */
  benchmark: boolean;
}

/**
 * Translate a query string, `location.search`, with or without its `?`. An
 * unknown key is ignored with a warning, as is a value given to ?benchmark,
 * and a key given more than once takes its last value, with a warning too. A
 * value outside ASCII is ignored as an unknown key is: the WASI shim tells the
 * reactor the length of its argv in UTF-16 units and then writes UTF-8, past
 * the end of the buffer.
 */
export function urlOptions(search: string): UrlOptions {
  const values = new Map<string, string>();
  const counts = new Map<string, number>();
  const warnings: string[] = [];
  for (const [key, value] of new URLSearchParams(search)) {
    if (!URL_OPTIONS.has(key) && key !== BENCHMARK_KEY) {
      warnings.push(`ignoring the unknown URL parameter ?${key}`);
      continue;
    }
    if (URL_OPTIONS.has(key) && /[^\0-\x7f]/.test(value)) {
      warnings.push(
        `ignoring the URL parameter ?${key}, since its value ${value}` +
          " is not all ASCII",
      );
      continue;
    }
    values.set(key, value);
    counts.set(key, (counts.get(key) ?? 0) + 1);
  }
  const given = (key: string, taking: string) => {
    const n = counts.get(key) ?? 0;
    if (n > 1) {
      warnings.push(`the URL parameter ?${key} is given ${n} times${taking}`);
    }
  };
  const args: string[] = [];
  const params: string[] = [];
  for (const [key, option] of URL_OPTIONS) {
    const value = values.get(key);
    if (value === undefined) continue;
    given(key, `; taking the last, ${value}`);
    args.push(`${option}=${value}`);
    params.push(`?${key}=${value}`);
  }
  const mode = values.get(BENCHMARK_KEY);
  if (mode !== undefined) {
    given(BENCHMARK_KEY, "");
    if (mode !== "") {
      warnings.push(
        `ignoring the value ${mode} of the URL parameter ?${BENCHMARK_KEY},` +
          " which takes none",
      );
    }
    args.push(...BENCHMARK_ARGS);
    params.push(`?${BENCHMARK_KEY}`);
  }
  return { args, params, warnings, benchmark: mode !== undefined };
}

/**
 * What the page says when the game refuses to start on the URL parameters
 * given: their names and values. The reason is the engine's message
 * on the console, not its exit status.
 */
export function rejectionMessage(params: string[]): string {
  const what =
    params.length === 1 ? "the URL parameter" : "one of the URL parameters";
  return (
    `The game does not accept ${what} ${params.join(", ")}` +
    " in the browser's address bar. The browser console says why."
  );
}
