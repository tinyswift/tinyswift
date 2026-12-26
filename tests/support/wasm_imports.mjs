// Runs a module that imports functions of its own (tests/wasm/host_imports.swift).
import { readFileSync } from 'node:fs';
import { WASI } from 'node:wasi';

const wasi = new WASI({ version: 'preview1' });
const module = new WebAssembly.Module(readFileSync(process.argv[2]));
let memory;
let logged = '';
const instance = new WebAssembly.Instance(module, {
    ...wasi.getImportObject(),
    env: {
        add: (a, b) => a + b,
        scale: (x, f) => x * f,
        // The upper bits are for the program to ignore.
        low_byte: (x) => Number(x),
        signed_byte: (x) => Number(x),
        negate: (b) => (b ? 0 : 1),
    },
    text: {
        log: (at, count) => {
            logged = new TextDecoder().decode(new Uint8Array(memory.buffer, at, count));
        },
    },
});
memory = instance.exports.memory;
wasi.start(instance);
console.log(logged);
