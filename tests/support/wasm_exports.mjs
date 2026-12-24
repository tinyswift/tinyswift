// Calls the `@_expose(wasm)` functions of tests/run/wasm_exports.swift:
// node wasm_exports.mjs module.wasm
import { readFile } from "node:fs/promises";
import { WASI } from "node:wasi";
import process from "node:process";

const wasi = new WASI({ version: "preview1", args: [process.argv[2]], returnOnExit: true });
const module = await WebAssembly.compile(await readFile(process.argv[2]));
const instance = await WebAssembly.instantiate(module, wasi.getImportObject());
// Node's WASI needs `_start` to run first; it runs the top-level code.
wasi.start(instance);
const e = instance.exports;
console.log("exports:", Object.keys(e).join(" "));
console.log(e.add(2, 40), e.add(2147483647, 1));
console.log(e.scale(1.5, 4));
console.log(e.count_words(3n));
console.log(e.isEven(4), e.isEven(255));
e.greet();
