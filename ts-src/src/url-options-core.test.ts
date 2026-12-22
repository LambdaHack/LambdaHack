import { readFileSync } from "node:fs";
import { describe, it, expect } from "vitest";
import {
  BENCHMARK_ARGS,
  BENCHMARK_KEY,
  URL_OPTIONS,
  rejectionMessage,
  urlOptions,
} from "./url-options-core.js";

const NONE = { args: [], params: [], warnings: [], benchmark: false };

describe("urlOptions (query string to the argv lhStart parses)", () => {
  it("passes nothing for an empty query, as the page always started", () => {
    expect(urlOptions("")).toEqual(NONE);
    expect(urlOptions("?")).toEqual(NONE);
  });
  it("maps each allowlisted key to its option's --key=value word", () => {
    expect(urlOptions("?fontset=dejavu&allFontsScale=1.5")).toEqual({
      args: ["--fontset=dejavu", "--allFontsScale=1.5"],
      params: ["?fontset=dejavu", "?allFontsScale=1.5"],
      warnings: [],
      benchmark: false,
    });
  });
  it("orders the args by the allowlist, not by the query", () => {
    expect(urlOptions("allFontsScale=2&fontset=binary").args).toEqual([
      "--fontset=binary",
      "--allFontsScale=2",
    ]);
  });
  it("ignores an unknown key with a warning", () => {
    expect(urlOptions("?utm_source=feed&allFontsScale=2")).toEqual({
      args: ["--allFontsScale=2"],
      params: ["?allFontsScale=2"],
      warnings: ["ignoring the unknown URL parameter ?utm_source"],
      benchmark: false,
    });
  });
  it("ignores a debug option the engine has but the allowlist lacks", () => {
    const r = urlOptions("?stopAfterFrames=1&automateAll=1");
    expect(r.args).toEqual([]);
    expect(r.warnings).toHaveLength(2);
  });
  it("matches keys case-sensitively, as the engine's options", () => {
    expect(urlOptions("?fontSet=dejavu").args).toEqual([]);
  });
  it("takes a duplicate's last value, with a warning", () => {
    expect(urlOptions("?fontset=binary&fontset=x&fontset=dejavu")).toEqual({
      args: ["--fontset=dejavu"],
      params: ["?fontset=dejavu"],
      warnings: [
        "the URL parameter ?fontset is given 3 times; taking the last, dejavu",
      ],
      benchmark: false,
    });
  });
  it("validates no value, leaving it to the engine's parser", () => {
    expect(urlOptions("?allFontsScale=big&fontset=").args).toEqual([
      "--fontset=",
      "--allFontsScale=big",
    ]);
  });
  it("ignores a value outside ASCII, which the WASI shim miscounts", () => {
    const r = urlOptions(
      "?fontset=" + encodeURIComponent("fu\u00dfgr\u00f6\u00dfe"),
    );
    expect(r).toEqual({
      ...NONE,
      warnings: [
        "ignoring the URL parameter ?fontset, since its value" +
          " fu\u00dfgr\u00f6\u00dfe is not all ASCII",
      ],
    });
    expect(urlOptions("?fontset=dejavu&fontset=%C3%9F").args).toEqual([
      "--fontset=dejavu",
    ]);
  });
  it("keeps a value one word, so it cannot pass an option of its own", () => {
    const r = urlOptions("?fontset=" + encodeURIComponent("x --benchmark"));
    expect(r.args).toEqual(["--fontset=x --benchmark"]);
  });
  it("decodes the value as the browser encodes it", () => {
    expect(urlOptions("?fontset=a%3Db+c").args).toEqual(["--fontset=a=b c"]);
  });
  it("holds the three keys of the record's ruling and no other", () => {
    expect([...URL_OPTIONS.keys(), BENCHMARK_KEY]).toEqual([
      "fontset",
      "allFontsScale",
      "benchmark",
    ]);
  });
});

describe("urlOptions' benchmark mode", () => {
  it("passes the benchmark game's options for ?benchmark", () => {
    expect(urlOptions("?benchmark")).toEqual({
      args: BENCHMARK_ARGS,
      params: ["?benchmark"],
      warnings: [],
      benchmark: true,
    });
  });
  it("passes them after the allowlist's options", () => {
    const r = urlOptions("?benchmark&fontset=dejavu");
    expect(r.args).toEqual(["--fontset=dejavu", ...BENCHMARK_ARGS]);
    expect(r.params).toEqual(["?fontset=dejavu", "?benchmark"]);
  });
  it("ignores a value given to it, with a warning", () => {
    expect(urlOptions("?benchmark=0")).toEqual({
      args: BENCHMARK_ARGS,
      params: ["?benchmark"],
      warnings: [
        "ignoring the value 0 of the URL parameter ?benchmark, which takes" +
          " none",
      ],
      benchmark: true,
    });
  });
  it("warns of it given more than once", () => {
    expect(urlOptions("?benchmark&benchmark=").warnings).toEqual([
      "the URL parameter ?benchmark is given 2 times",
    ]);
  });
  it("plays the Makefile's benchFrontendCrawl game, flag for flag", () => {
    const make = readFileSync(
      new URL("../../Makefile", import.meta.url),
      "utf8",
    );
    const rng = /^RNGOPTS=(.*)$/m.exec(make)?.[1];
    const recipe = /^benchFrontendCrawl:\n\t\$\$\(cabal list-bin \S+\) (.*)$/m
      .exec(make)?.[1]
      .replace("$(RNGOPTS)", rng ?? "");
    const words = [...(recipe ?? "").matchAll(/"([^"]*)"|(\S+)/g)].map(
      (m) => m[1] ?? m[2],
    );
    expect(rng).toBeDefined();
    expect(words).toEqual(BENCHMARK_ARGS);
  });
});

describe("rejectionMessage", () => {
  it("names the one parameter given", () => {
    expect(rejectionMessage(["?allFontsScale=big"])).toBe(
      "The game does not accept the URL parameter ?allFontsScale=big" +
        " in the browser's address bar. The browser console says why.",
    );
  });
  it("names every parameter given, there being no telling which failed", () => {
    expect(rejectionMessage(["?fontset=x", "?allFontsScale=2"])).toBe(
      "The game does not accept one of the URL parameters ?fontset=x," +
        " ?allFontsScale=2 in the browser's address bar. The browser console" +
        " says why.",
    );
  });
});
