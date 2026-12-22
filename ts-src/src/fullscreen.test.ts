// @vitest-environment jsdom
// The fullscreen wiring in a browser without the Fullscreen API, as jsdom is.
import { describe, it, expect } from "vitest";
import { leaveFullscreen } from "./fullscreen.js";

describe("leaveFullscreen", () => {
  it("does nothing in a browser without the Fullscreen API", () => {
    expect(document.fullscreenElement).toBeUndefined();
    expect(leaveFullscreen).not.toThrow();
  });
});
