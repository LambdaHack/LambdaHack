// The errors nobody catches on the page. A wasm trap, a lack of memory or a
// throw out of an import reaches the caller of lhStart only while the RTS still
// runs inside that call; in a later task of its scheduler it settles no promise
// of the game's, and what is left of it is an uncaught error. No DOM; the
// wiring is loader.ts.

/**
 * A promise that the first uncaught error of the page rejects with that error,
 * `page` being its window. Not counted are an event that carries no error, such
 * as the notice of a ResizeObserver's loop, and an error whose stack names a
 * browser extension, whose scripts share the page's window: neither ends the
 * game.
 */
export function uncaughtError(page: EventTarget): Promise<never> {
  return new Promise((_, no) => {
    const seen = (e: unknown) => {
      const { stack } = (e ?? {}) as { stack?: unknown };
      if (e && !String(stack).includes("-extension://")) no(e);
    };
    page.addEventListener("error", (e) => seen((e as ErrorEvent).error));
    page.addEventListener("unhandledrejection", (e) =>
      seen((e as PromiseRejectionEvent).reason),
    );
  });
}
