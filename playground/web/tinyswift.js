// The playground's engine, shared by the page and the Node test: compiles
// Swift with the tinyswift compiler (itself a Wasm module) and runs the
// result with a minimal WASI preview 1 host (stdout, stderr, exit).

export class Compiler {
    static async load(bytes) {
        const { instance } = await WebAssembly.instantiate(bytes, {});
        return new Compiler(instance.exports);
    }

    constructor(exports) {
        this.x = exports;
    }

    // Returns { ok: true, wasm: Uint8Array } or { ok: false, error: string }.
    // The Swift module is named after `file`, as on the command line.
    compile(source, file = "main.swift") {
        const enc = new TextEncoder();
        const name = enc.encode(file);
        const src = enc.encode(source);
        const ptr = this.x.ts_buffer(name.length + src.length);
        const buf = new Uint8Array(this.x.memory.buffer, ptr, name.length + src.length);
        buf.set(name);
        buf.set(src, name.length);
        let status;
        try {
            status = this.x.ts_compile(name.length, src.length);
        } catch (e) {
            return { ok: false, error: `internal compiler error: ${e.message}` };
        }
        const out = this.result();
        return status === 0 ? { ok: true, wasm: out } : { ok: false, error: new TextDecoder().decode(out) };
    }

    // Returns { ok: true, text: string } (the source run through
    // `tinyswift fmt`) or { ok: false, error: string }.
    format(source) {
        const src = new TextEncoder().encode(source);
        const ptr = this.x.ts_buffer(src.length);
        new Uint8Array(this.x.memory.buffer, ptr, src.length).set(src);
        const status = this.x.ts_format(src.length);
        const out = new TextDecoder().decode(this.result());
        return status === 0 ? { ok: true, text: out } : { ok: false, error: out };
    }

    result() {
        return new Uint8Array(this.x.memory.buffer, this.x.ts_result_ptr(), this.x.ts_result_len()).slice();
    }
}

class Exit extends Error {
    constructor(code) {
        super(`exit ${code}`);
        this.code = code;
    }
}

// Runs a compiled program. `write(fd, text)` receives its output.
// Returns the exit status (134 for a trap, as the command line reports).
export async function run(wasm, write) {
    let memory;
    const decoder = new TextDecoder();
    const wasi = {
        fd_write(fd, iovs, iovsLen, nwritten) {
            const view = new DataView(memory.buffer);
            let total = 0;
            for (let i = 0; i < iovsLen; i++) {
                const ptr = view.getUint32(iovs + 8 * i, true);
                const len = view.getUint32(iovs + 8 * i + 4, true);
                write(fd, decoder.decode(new Uint8Array(memory.buffer, ptr, len)));
                total += len;
            }
            view.setUint32(nwritten, total, true);
            return 0;
        },
        proc_exit(code) {
            throw new Exit(code);
        },
    };
    const { instance } = await WebAssembly.instantiate(wasm, { wasi_snapshot_preview1: wasi });
    memory = instance.exports.memory;
    try {
        instance.exports._start();
        return 0;
    } catch (e) {
        if (e instanceof Exit) return e.code;
        write(2, `wasm trap: ${e.message}\n`);
        return 134;
    }
}
