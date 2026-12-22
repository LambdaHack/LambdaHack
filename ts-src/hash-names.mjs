// Puts a hash of its contents into the name of each script of a deployed
// page and of its wasm, and the new names into the files that load them. The
// wasm, its glue and the bundle work only together, since the glue names its
// functions by their order in a Haskell module, and a browser keeps a file for
// as long as the server allows, each file for another time. So under fixed
// names a player who returns after a deploy could get the wasm of one build
// with the glue of another, where a name calls another function. The files of
// an earlier deploy are deleted, so that a page kept from it says that a file
// is missing, and a reload gets the new page.
//
// Usage: node hash-names.mjs <site-dir>, the page's files in it under the names
// they are built with. Exit 0 when it renamed them, 2 when it did not: usage, a
// file missing, or one not named once, as `./NAME`, in the file that loads it.

import { createHash } from "node:crypto";
import {
  readFileSync,
  readdirSync,
  renameSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { extname, join } from "node:path";

// Each file with the one that loads it, which is renamed after it, its own
// contents changing with the name put into it.
const LOADED_BY = [
  ["LambdaHack.wasm", "bundle.js"],
  ["ghc_wasm_jsffi.mjs", "bundle.js"],
  ["bundle.js", "index.html"],
  ["lz-string.min.js", "index.html"],
];

function refuse(msg) {
  console.error("hash-names.mjs: " + msg);
  process.exit(2);
}
const site = process.argv[2];
if (!site || process.argv.length > 3) refuse("usage: node hash-names.mjs DIR");

// NAME.EXT with a hash before the extension.
const hashed = (name, hash) => {
  const ext = extname(name);
  return `${name.slice(0, -ext.length)}.${hash}${ext}`;
};
try {
  for (const file of readdirSync(site)) {
    const hash = /\.([0-9a-f]{16})\.\w+$/.exec(file)?.[1];
    if (hash && LOADED_BY.some(([name]) => hashed(name, hash) === file)) {
      rmSync(join(site, file));
    }
  }
  for (const [name, loader] of LOADED_BY) {
    const contents = readFileSync(join(site, name));
    const hash = createHash("sha256").update(contents).digest("hex");
    const to = hashed(name, hash.slice(0, 16));
    const parts = readFileSync(join(site, loader), "utf8").split(`./${name}`);
    if (parts.length !== 2) {
      refuse(`${loader} names ./${name} ${parts.length - 1} times, not once`);
    }
    writeFileSync(join(site, loader), parts.join(`./${to}`));
    renameSync(join(site, name), join(site, to));
  }
} catch (e) {
  refuse(e.message);
}
