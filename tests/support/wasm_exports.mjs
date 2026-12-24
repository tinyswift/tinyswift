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
// Strings: UTF-8 bytes in memory from `cabi_realloc`; a string result is
// the address of its bytes' address and length.
const enc = new TextEncoder();
const dec = new TextDecoder();
function pass(s) {
    const b = enc.encode(s);
    const p = e.cabi_realloc(0, 0, 1, b.length);
    new Uint8Array(e.memory.buffer, p, b.length).set(b);
    return [p, b.length];
}
function take(area) {
    const v = new DataView(e.memory.buffer);
    return dec.decode(new Uint8Array(e.memory.buffer, v.getUint32(area, true), v.getUint32(area + 4, true)));
}
console.log(take(e.welcome(...pass("Node 🌍"), 2)));
console.log(take(e.welcome(...pass(""), 1)));
console.log(e.count_chars(...pass("héllo")));
