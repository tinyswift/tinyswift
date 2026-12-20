// Runs a WASI module with Node.js: node wasi_run.mjs module.wasm [args...]
// Exits with the module's exit status (traps report status 134).
import { readFile } from "node:fs/promises";
import { WASI } from "node:wasi";
import process from "node:process";

const [path, ...args] = process.argv.slice(2);
// The working directory is the first preopened directory (fd 3), as with
// `wasmtime run --dir .`.
const wasi = new WASI({ version: "preview1", args: [path, ...args], preopens: { ".": "." }, returnOnExit: true });
const module = await WebAssembly.compile(await readFile(path));
const instance = await WebAssembly.instantiate(module, wasi.getImportObject());
let code;
try {
    code = wasi.start(instance);
} catch (e) {
    process.stderr.write(`wasm trap: ${e.message}\n`);
    code = 134;
}
process.exitCode = code ?? 0;
