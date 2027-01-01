// The text by which the page's banner tells of a failure. No DOM; the wiring is
// loader.ts.

/**
 * What the banner says of an error: what failed, the error's message and where
 * the details are. A message of the engine or of a browser may be a whole
 * sentence, with its full stop.
 */
export function failureMessage(what: string, e: unknown): string {
  const message = e instanceof Error ? e.message : String(e);
  const stop = message.endsWith(".") ? "" : ".";
  return `${what}: ${message}${stop} See console for details.`;
}
