import { describe, it, expect } from "vitest";
import { uncaughtError } from "./uncaught-core.js";

// What the browser fires at the window for an error nobody caught, bare events
// carrying what uncaughtError reads.
const thrown = (error: unknown) =>
  Object.assign(new Event("error"), { error, message: "said" });
const rejected = (reason: unknown) =>
  Object.assign(new Event("unhandledrejection"), { reason });

// What uncaughtError's promise is rejected with once the events are fired, and
// "nothing" where it stays pending.
async function seen(...events: Event[]): Promise<unknown> {
  const page = new EventTarget();
  const uncaught = uncaughtError(page);
  for (const e of events) page.dispatchEvent(e);
  return Promise.race([uncaught, Promise.resolve("nothing")]).catch((e) => e);
}

describe("uncaughtError, the faults that escape lhStart's promise", () => {
  const trap = new WebAssembly.RuntimeError("memory access out of bounds");
  it("is rejected with an error thrown out of the page's task", async () => {
    expect(await seen(thrown(trap))).toBe(trap);
  });
  it("is rejected with the reason of a promise's rejection", async () => {
    expect(await seen(rejected(trap))).toBe(trap);
  });
  it("keeps the first of several, the others following from it", async () => {
    const next = new Error("schedule: re-entered unsafely");
    expect(await seen(rejected(trap), thrown(next))).toBe(trap);
  });
  it("leaves alone an event without an error, as a ResizeObserver's", async () => {
    expect(await seen(thrown(null), thrown(undefined))).toBe("nothing");
  });
  it("leaves alone an error of a browser extension's script", async () => {
    const wallet = new Error("Disconnected");
    wallet.stack = "Error: Disconnected\n  at chrome-extension://id/in.js:1:1";
    expect(await seen(rejected(wallet), thrown(wallet))).toBe("nothing");
    expect(await seen(rejected(wallet), thrown(trap))).toBe(trap);
  });
});
