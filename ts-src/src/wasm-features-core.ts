// The one WebAssembly feature the reactor needs that code from ghc-wasm-meta's
// stock toolchain does not: tail calls, which the toolchain the deploy builds
// it with emits (R5c, B.21 of docs/wasm-frontend-unified-plan.md), a browser
// without them failing to compile the reactor at all.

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
