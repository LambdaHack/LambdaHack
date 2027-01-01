import { describe, it, expect } from "vitest";
import { failureMessage } from "./failure-core.js";

describe("failureMessage", () => {
  const said = "The game crashed: no such font. See console for details.";

  it("ends the error's message with a full stop", () => {
    expect(failureMessage("The game crashed", new Error("no such font"))).toBe(
      said,
    );
  });

  it("adds no full stop to a message that has one", () => {
    expect(failureMessage("The game crashed", new Error("no such font."))).toBe(
      said,
    );
  });

  it("says a thrown value that is no Error", () => {
    expect(failureMessage("The game crashed", "no such font")).toBe(said);
  });
});
