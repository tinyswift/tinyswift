#!/bin/sh
# Builds the playground into playground/dist: the compiler as Wasm, the
# page, its engine and the example programs. Serve dist/ over HTTP.
set -eu
cd "$(dirname "$0")"
cargo build --release --target wasm32-unknown-unknown
rm -rf dist
mkdir -p dist
cp target/wasm32-unknown-unknown/release/tinyswift_playground.wasm dist/tinyswift.wasm
cp web/index.html web/tinyswift.js dist/
node -e '
const fs = require("fs");
const out = {};
for (const f of fs.readdirSync("../examples").filter((f) => f.endsWith(".swift")).sort()) {
    out[f.replace(/\.swift$/, "")] = fs.readFileSync("../examples/" + f, "utf8");
}
fs.writeFileSync("dist/examples.json", JSON.stringify(out, null, 1));
'
echo "playground built in $(pwd)/dist"
