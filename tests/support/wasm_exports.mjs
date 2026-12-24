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
// Arrays: elements laid out in memory from `cabi_realloc`, like strings.
function passArray(T, xs) {
    const p = e.cabi_realloc(0, 0, T.BYTES_PER_ELEMENT, xs.length * T.BYTES_PER_ELEMENT);
    new T(e.memory.buffer, p, xs.length).set(xs);
    return [p, xs.length];
}
function takeArray(T, area) {
    const v = new DataView(e.memory.buffer);
    return Array.from(new T(e.memory.buffer, v.getUint32(area, true), v.getUint32(area + 4, true)));
}
console.log(e.total(...passArray(Int32Array, [1, 2, -3, 100])), e.total(0, 0));
console.log(takeArray(Float64Array, e.squares(4)).join(" "), takeArray(Float64Array, e.squares(0)).length);
console.log(takeArray(Uint8Array, e.flip(...passArray(Uint8Array, [1, 0, 0]))).join(" "));
// Lists of strings: an address and a length per string.
function passStrings(xs) {
    return passArray(Uint32Array, xs.flatMap(pass)).map((v, i) => (i == 1 ? v / 2 : v));
}
function takeStrings(area) {
    const v = new DataView(e.memory.buffer);
    const [p, n] = [v.getUint32(area, true), v.getUint32(area + 4, true)];
    const out = [];
    for (let i = 0; i < n; i++) {
        const [q, m] = [v.getUint32(p + 8 * i, true), v.getUint32(p + 8 * i + 4, true)];
        out.push(dec.decode(new Uint8Array(e.memory.buffer, q, m)));
    }
    return out;
}
console.log(takeStrings(e.words(...pass("Node is  🌍"))).join("|"), takeStrings(e.words(...pass(""))).length);
console.log(take(e.join_all(...passStrings(["a", "", "é"]), ...pass(", "))));
// Records: fields as parameters; a result in memory, each field aligned.
{
    const v = () => new DataView(e.memory.buffer);
    const m = e.midpoint(0, 0, 2, 4);
    console.log(v().getFloat64(m, true), v().getFloat64(m + 8, true), e.norm(3, 4));
    const s = e.summarize(...passArray(Float64Array, [1, 2, 6]));
    console.log(v().getInt32(s, true), v().getFloat64(s + 8, true), v().getUint8(s + 16));
}
// Enums: the case's index.
console.log(e.turn(0, 1), e.turn(3, 1), e.turn(1, 0));
// Variants: the case's index and a payload; a result in memory.
{
    const v = () => new DataView(e.memory.buffer);
    const r = e.measure(21.5, 1);
    const [tag, c] = [v().getUint8(r), v().getFloat64(r + 8, true)];
    console.log(e.celsius(1, 212), tag, c, v().getUint8(e.measure(1, 0)));
}
