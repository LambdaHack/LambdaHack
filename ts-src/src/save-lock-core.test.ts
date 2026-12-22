import { describe, it, expect } from "vitest";
import { SAVE_LOCK, whenShown, withSaveLock } from "./save-lock-core.js";

// A lock manager of one exclusive lock, which grants a request once the lock
// is free and rejects one whose signal aborts first, as the browser's does.
function lockManager() {
  let last: Promise<unknown> = Promise.resolve();
  const names: string[] = [];
  const request = (
    name: string,
    options: { signal: AbortSignal },
    callback: () => Promise<void>,
  ) => {
    names.push(name);
    const { signal } = options;
    const aborted = new Promise<"aborted">((ok) =>
      signal.addEventListener("abort", () => ok("aborted")),
    );
    const before = last;
    const run = Promise.race([before, aborted]).then((r) => {
      if (r === "aborted") throw signal.reason;
      return callback();
    });
    last = Promise.allSettled([before, run]);
    return run;
  };
  return { names, locks: { request } as unknown as LockManager };
}

// A game that runs until told to end or to crash.
function game() {
  const g = { started: false, end: () => {}, crash: (_: Error) => {} };
  const play = () => {
    g.started = true;
    return new Promise<void>((ok, no) => {
      g.end = ok;
      g.crash = no;
    });
  };
  return { g, play };
}

const never = () => {
  throw new Error("refused");
};

// A page the browser may put into its back/forward cache and restore, on the
// saves given, which any of its tabs may change.
function page(saves: { stored: string }) {
  const events = new EventTarget();
  const fire = (type: string) =>
    events.dispatchEvent(Object.assign(new Event(type), { persisted: true }));
  const p = { reloads: 0, cache: () => fire("pagehide") };
  return {
    p,
    restore: () => fire("pageshow"),
    around: {
      events,
      saves: () => saves.stored,
      reload: () => void p.reloads++,
    },
  };
}

// A page that stays open.
const open = page({ stored: "" }).around;

const settle = () => new Promise((ok) => setTimeout(ok, 5));

describe("withSaveLock, one game at a time on the saves", () => {
  it("refuses a second game while the first runs, starting none", async () => {
    const { locks, names } = lockManager();
    const first = game();
    const second = game();
    const done = withSaveLock(locks, first.play, never, open);
    let refused = 0;
    await withSaveLock(locks, second.play, () => void refused++, open, 20);
    expect(first.g.started).toBe(true);
    expect(second.g.started).toBe(false);
    expect(refused).toBe(1);
    expect(names).toEqual([SAVE_LOCK, SAVE_LOCK]);
    first.g.end();
    await done;
  });
  it("starts a game once the one before it ends within the wait", async () => {
    const { locks } = lockManager();
    const first = game();
    const second = game();
    const done = withSaveLock(locks, first.play, never, open);
    const next = withSaveLock(locks, second.play, never, open, 5000);
    await settle();
    expect(second.g.started).toBe(false);
    first.g.end();
    await done;
    await settle();
    expect(second.g.started).toBe(true);
    second.g.end();
    await next;
  });
  it("passes on a failure of the game, refusing nothing", async () => {
    const { locks } = lockManager();
    const { g, play } = game();
    const done = withSaveLock(locks, play, never, open);
    await settle();
    g.crash(new Error("crashed"));
    await expect(done).rejects.toThrow("crashed");
  });
  it("plays without a lock where the browser offers none", async () => {
    const { g, play } = game();
    const done = withSaveLock(undefined, play, never, open);
    expect(g.started).toBe(true);
    g.end();
    await done;
  });
  it("plays without a lock where the browser fails to give one", async () => {
    const request = () => Promise.reject(new Error("no locks here"));
    const { g, play } = game();
    const done = withSaveLock(
      { request } as unknown as LockManager,
      play,
      never,
      open,
    );
    await settle();
    expect(g.started).toBe(true);
    g.end();
    await done;
  });
  it("refuses a second game in a browser with no AbortSignal.timeout", async () => {
    const timeout = AbortSignal.timeout;
    Reflect.deleteProperty(AbortSignal, "timeout");
    try {
      const { locks } = lockManager();
      const first = game();
      const done = withSaveLock(locks, first.play, never, open);
      let refused = 0;
      await withSaveLock(locks, game().play, () => void refused++, open, 20);
      expect(refused).toBe(1);
      first.g.end();
      await done;
    } finally {
      AbortSignal.timeout = timeout;
    }
  });
});

describe("withSaveLock, a page left and returned to", () => {
  it("holds no lock while cached, and takes it again to go on", async () => {
    const { locks } = lockManager();
    const { p, restore, around } = page({ stored: "mine" });
    const { g, play } = game();
    let starts = 0;
    const counted = () => (starts++, play());
    const done = withSaveLock(locks, counted, never, around);
    await settle();
    p.cache();
    const other = game();
    const between = withSaveLock(locks, other.play, never, open);
    await settle();
    expect(other.g.started).toBe(true);
    other.g.end();
    await between;
    restore();
    await settle();
    let refused = 0;
    await withSaveLock(locks, game().play, () => void refused++, open, 20);
    expect(refused).toBe(1);
    expect(p.reloads).toBe(0);
    expect(starts).toBe(1);
    g.end();
    await done;
  });
  it("reloads where another tab changed the saves meanwhile", async () => {
    const { locks } = lockManager();
    const saves = { stored: "mine" };
    const { p, restore, around } = page(saves);
    const done = withSaveLock(locks, game().play, never, around);
    await settle();
    p.cache();
    saves.stored = "of the other tab";
    restore();
    await done;
    expect(p.reloads).toBe(1);
  });
  it("reloads where another tab plays when it returns", async () => {
    const { locks } = lockManager();
    const { p, restore, around } = page({ stored: "mine" });
    const done = withSaveLock(locks, game().play, never, around, 20);
    await settle();
    p.cache();
    const other = game();
    const between = withSaveLock(locks, other.play, never, open);
    await settle();
    restore();
    await done;
    expect(p.reloads).toBe(1);
    other.g.end();
    await between;
  });
  it("goes on where the browser itself dropped the lock", async () => {
    // As Safari does, rejecting the request, when it caches the page.
    const { p, restore, around } = page({ stored: "mine" });
    let drop = () => {};
    let requests = 0;
    const request = (
      _name: string,
      _options: unknown,
      callback: () => Promise<void>,
    ) => {
      requests++;
      return new Promise<void>((ok, no) => {
        drop = () => no(new DOMException("suspended", "AbortError"));
        void callback().then(() => setTimeout(ok, 1), no);
      });
    };
    const { g, play } = game();
    const done = withSaveLock(
      { request } as unknown as LockManager,
      play,
      never,
      around,
    );
    p.cache();
    drop();
    restore();
    await settle();
    expect(requests).toBe(2);
    expect(p.reloads).toBe(0);
    g.end();
    await done;
  });
  it("keeps the lock where the page is left and not cached", async () => {
    const { locks } = lockManager();
    const { around } = page({ stored: "mine" });
    const { g, play } = game();
    const done = withSaveLock(locks, play, never, around);
    await settle();
    around.events.dispatchEvent(
      Object.assign(new Event("pagehide"), { persisted: false }),
    );
    let refused = 0;
    await withSaveLock(locks, game().play, () => void refused++, open, 20);
    expect(refused).toBe(1);
    g.end();
    await done;
  });
});

describe("whenShown, the wait of a page the browser prerenders", () => {
  it("ends at once on a page not prerendered", async () => {
    await whenShown(new EventTarget() as unknown as Document);
  });
  it("ends when a prerendered page is shown", async () => {
    const doc = Object.assign(new EventTarget(), { prerendering: true });
    let shown = false;
    const wait = whenShown(doc as unknown as Document).then(() => {
      shown = true;
    });
    await settle();
    expect(shown).toBe(false);
    doc.dispatchEvent(new Event("prerenderingchange"));
    await wait;
    expect(shown).toBe(true);
  });
});
