// One game at a time on the saves of a browser: the saves are localStorage
// items, which every tab of the page shares, and two games would each replace
// the saves of the other. So the page takes a lock of the browser's Web Locks
// API before it plays, which the browser releases when the tab goes, however
// it goes. A page restored from the back/forward cache plays without it, until
// it has the lock again or gives up after LOCK_WAIT_MS. Natively a locked file
// does the same (withLockFile of Common/HSFile.hs). No DOM; the wiring is
// loader.ts.

/** The name of the lock, one for the origin, as the saves are. */
export const SAVE_LOCK = "LambdaHack saves";

/**
 * How long to wait for the lock, so that a page being reloaded has the time to
 * release it.
 */
export const LOCK_WAIT_MS = 2000;

/** The banner's text where another tab holds the lock. */
export const ALREADY_RUNNING =
  "LambdaHack is already running in another tab or window of this browser." +
  " Close that tab or window, then reload this page to play here.";

/** What the lock needs of the page that holds it. */
export interface LockingPage {
  /** What the browser fires the page's pagehide and pageshow at, its window. */
  events: EventTarget;
  /** The saves as they are stored now, for a comparison. */
  saves: () => string;
  reload: () => void;
}

/**
 * Play holding the lock until the promise `play` returns settles, or call
 * `refuse` where another tab keeps the lock for `waitMs`. Where the browser
 * offers no locks, as on a page served over plain HTTP from another machine,
 * or fails to give one, play without it.
 *
 * A page the player leaves, if the browser caches it, so that Back restores it
 * with its game, releases the lock, since a browser may drop it there unasked
 * or keep it, refusing the game to a new tab. Once restored, the page asks for
 * the lock again while its game goes on. It reloads where another tab keeps the
 * lock for `waitMs` or where the saves changed meanwhile, lest it replace them,
 * also where the change is a save of this page that was under way.
 */
export async function withSaveLock(
  locks: LockManager | undefined,
  play: () => Promise<void>,
  refuse: () => void,
  page: LockingPage,
  waitMs = LOCK_WAIT_MS,
): Promise<void> {
  if (!locks) return play();
  // While the page is cached: the saves it left and its restoring.
  let cached: { saves: string; restored: Promise<unknown> } | undefined;
  const untilCached = (game: Promise<void>) =>
    new Promise<void>((ok, no) => {
      game.then(ok, no);
      page.events.addEventListener(
        "pagehide",
        (e) => {
          if (!(e as PageTransitionEvent).persisted) return;
          const restored = new Promise((shown) =>
            page.events.addEventListener("pageshow", shown, { once: true }),
          );
          cached = { saves: page.saves(), restored };
          ok();
        },
        { once: true },
      );
    });
  const hold = async (game: () => Promise<void>, denied: () => void) => {
    // AbortSignal.timeout is missing from some browsers that have locks.
    const wait = new AbortController();
    setTimeout(() => wait.abort(), waitMs);
    let granted = false;
    try {
      await locks.request(SAVE_LOCK, { signal: wait.signal }, () => {
        granted = true;
        return untilCached(game());
      });
    } catch (e) {
      // A browser that drops the lock of a page it caches says so here.
      if (cached) return;
      if (granted) throw e;
      if (!wait.signal.aborted) return game();
      denied();
    }
  };
  let game = Promise.resolve();
  await hold(() => (game = play()), refuse);
  while (cached) {
    const { saves, restored } = cached;
    cached = undefined;
    await restored;
    await hold(async () => {
      if (page.saves() === saves) return game;
      page.reload();
    }, page.reload);
  }
}

/**
 * Resolve once the page is shown to the player, which is at once unless
 * the browser prerenders it: a page being prerendered is given no lock until
 * it is shown, however long that takes.
 */
export function whenShown(
  doc: Document & { prerendering?: boolean },
): Promise<void> {
  return new Promise((ok) => {
    if (!doc.prerendering) ok();
    else {
      doc.addEventListener("prerenderingchange", () => ok(), { once: true });
    }
  });
}
