// What the game needs of the browser and may not get, checked before it loads.
// One is WebAssembly's tail calls, which code from ghc-wasm-meta's stock
// toolchain does not need: the toolchain the deploy builds the reactor with
// emits them (R5c, B.21 of docs/wasm-frontend-unified-plan.md), a browser
// without them failing to compile the reactor at all. The other is the page's
// storage, which a player may deny it.

// A module of one function that tail-calls itself, which a browser without
// WebAssembly's tail calls refuses to validate.
export const TAIL_CALL_PROBE = new Uint8Array([
  // The magic number and version 1.
  0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00,
  // The type section: one type, of no parameters and no results.
  0x01, 0x04, 0x01, 0x60, 0x00, 0x00,
  // The function section: one function, of that type.
  0x03, 0x02, 0x01, 0x00,
  // The code section: its body, no locals, return_call 0, end.
  0x0a, 0x06, 0x01, 0x04, 0x00, 0x12, 0x00, 0x0b,
]);

// The banner's text where the probe does not validate.
export const NO_TAIL_CALLS =
  "LambdaHack cannot start: this browser lacks WebAssembly tail calls," +
  " which the game needs. Every major browser updated since December 2024" +
  " has them.";

// Whether `validate`, the page's WebAssembly.validate, accepts the probe.
export function hasTailCalls(
  validate: (bytes: BufferSource) => boolean,
): boolean {
  return validate(TAIL_CALL_PROBE);
}

// The banner's text where the browser denies the page its storage.
export const NO_STORAGE =
  "LambdaHack cannot start: this browser does not let the page store data," +
  " which the game needs for its saves and settings. Allow this site to store" +
  " data (cookies and site data), then reload this page.";

// Whether the storage `get` returns, the page's localStorage, can be read:
// where the browser denies it, getting it or reading it throws.
export function hasStorage(get: () => Storage): boolean {
  try {
    get().getItem("");
    return true;
  } catch {
    return false;
  }
}
