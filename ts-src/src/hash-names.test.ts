// ../hash-names.mjs, run as the Makefile's deployPage runs it, on small files
// under the names of the page's.
import { execFileSync } from "node:child_process";
import {
  mkdtempSync,
  readFileSync,
  readdirSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import { describe, it, expect, beforeEach, afterEach } from "vitest";

const SCRIPT = fileURLToPath(new URL("../hash-names.mjs", import.meta.url));

let site: string;
beforeEach(() => (site = mkdtempSync(join(tmpdir(), "hash-names-"))));
afterEach(() => rmSync(site, { recursive: true }));

const HTML =
  '<script src="./lz-string.min.js"></script>' +
  '<script type="module" src="./bundle.js"></script>';

// Deploys a page whose wasm holds `wasm` over whatever is in the site.
function deploy(wasm: string, html = HTML): string[] {
  const files = {
    "index.html": html,
    "bundle.js": 'fetch("./LambdaHack.wasm"); import("./ghc_wasm_jsffi.mjs");',
    "ghc_wasm_jsffi.mjs": "glue",
    "lz-string.min.js": "lz",
    "LambdaHack.wasm": wasm,
    "font.woff": "font",
  };
  for (const [name, text] of Object.entries(files)) {
    writeFileSync(join(site, name), text);
  }
  execFileSync(process.execPath, [SCRIPT, site], { stdio: "pipe" });
  return readdirSync(site).sort();
}
const read = (name: string) => readFileSync(join(site, name), "utf8");
// The one file a name with a hash in it matches.
const only = (files: string[], pattern: RegExp) => {
  const found = files.filter((f) => pattern.test(f));
  expect(found).toHaveLength(1);
  return found[0];
};
const WASM = /^LambdaHack\.[0-9a-f]{16}\.wasm$/;
const GLUE = /^ghc_wasm_jsffi\.[0-9a-f]{16}\.mjs$/;
const BUNDLE = /^bundle\.[0-9a-f]{16}\.js$/;
const LZ = /^lz-string\.min\.[0-9a-f]{16}\.js$/;

describe("hash-names.mjs, the deployed page's scripts and wasm", () => {
  it("names each by its contents, in the files that load it, too", () => {
    const files = deploy("one");
    const bundle = only(files, BUNDLE);
    expect(files).toHaveLength(6);
    expect(read("index.html")).toBe(
      `<script src="./${only(files, LZ)}"></script>` +
        `<script type="module" src="./${bundle}"></script>`,
    );
    expect(read(bundle)).toBe(
      `fetch("./${only(files, WASM)}"); import("./${only(files, GLUE)}");`,
    );
  });
  it("gives a changed wasm and its bundle new names and drops the old", () => {
    const one = deploy("one");
    expect(deploy("one")).toEqual(one);
    const two = deploy("two");
    expect(two).toHaveLength(6);
    for (const p of [WASM, BUNDLE]) expect(only(two, p)).not.toBe(only(one, p));
    for (const p of [GLUE, LZ]) expect(only(two, p)).toBe(only(one, p));
  });
  it("fails where a file to rename is not loaded by its name, once", () => {
    expect(() => deploy("one", HTML.replace("lz-string", "lz"))).toThrow(
      "index.html names ./lz-string.min.js 0 times, not once",
    );
    expect(() => deploy("one", HTML + HTML)).toThrow(
      "index.html names ./bundle.js 2 times, not once",
    );
  });
});
