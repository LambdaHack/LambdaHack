import { describe, it, expect } from "vitest";
import {
  TAIL_CALL_PROBE,
  hasStorage,
  hasTailCalls,
} from "./wasm-features-core.js";

// Whether the probe validates depends on the engine, node 18 lacking tail calls
// and node 26 having them, so these cases hold under either.
describe("hasTailCalls, the page's check before it compiles", () => {
  it("answers what validate answers of the probe", () => {
    const seen: BufferSource[] = [];
    const answer = (a: boolean) => (b: BufferSource) => {
      seen.push(b);
      return a;
    };
    expect(hasTailCalls(answer(true))).toBe(true);
    expect(hasTailCalls(answer(false))).toBe(false);
    expect(seen).toEqual([TAIL_CALL_PROBE, TAIL_CALL_PROBE]);
  });
  it("is valid with call in place of its return_call", () => {
    const at = TAIL_CALL_PROBE.length - 3;
    expect(TAIL_CALL_PROBE[at]).toBe(0x12);
    expect(TAIL_CALL_PROBE[at + 2]).toBe(0x0b);
    const plain = TAIL_CALL_PROBE.slice();
    plain[at] = 0x10;
    expect(WebAssembly.validate(plain)).toBe(true);
  });
});

describe("hasStorage, the page's check before it loads the game", () => {
  const storage = (getItem: () => string | null) =>
    ({ getItem }) as unknown as Storage;
  const denied = () => {
    throw new DOMException("The operation is insecure.", "SecurityError");
  };
  it("holds of a storage that can be read, empty or not", () => {
    expect(hasStorage(() => storage(() => null))).toBe(true);
    expect(hasStorage(() => storage(() => "item"))).toBe(true);
  });
  it("fails where the browser denies it, or offers none", () => {
    expect(hasStorage(denied)).toBe(false);
    expect(hasStorage(() => storage(denied))).toBe(false);
    expect(hasStorage(() => null as unknown as Storage)).toBe(false);
  });
});
