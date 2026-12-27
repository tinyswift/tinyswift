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

// Runs a compiled program. `write(fd, text)` receives its output; `stdin`
// is its standard input and `args` its command-line arguments after the
// program name. Files live in `files`, a Map from path to bytes (a fresh
// one by default). Returns the exit status (134 for a trap, as the command
// line reports).
export async function run(wasm, write, { stdin = "", args = [], files = new Map() } = {}) {
    let memory;
    const decoder = new TextDecoder();
    const input = new TextEncoder().encode(stdin);
    let inputPos = 0;
    const argv = ["main", ...args].map((a) => new TextEncoder().encode(a + "\0"));
    // Open files (fd 4 on; fd 3 is the working directory): path, position,
    // and whether the file is being written.
    const open = new Map();
    let nextFd = 4;
    const pathAt = (ptr, len) => decoder.decode(new Uint8Array(memory.buffer, ptr, len));
    const wasi = {
        fd_read(fd, iovs, iovsLen, nread) {
            const view = new DataView(memory.buffer);
            const file = open.get(fd);
            if (fd !== 0 && !file) return 8; // EBADF
            let total = 0;
            for (let i = 0; i < iovsLen; i++) {
                const ptr = view.getUint32(iovs + 8 * i, true);
                const len = view.getUint32(iovs + 8 * i + 4, true);
                let chunk;
                if (file) {
                    chunk = files.get(file.path).subarray(file.pos, file.pos + len);
                    file.pos += chunk.length;
                } else {
                    chunk = input.subarray(inputPos, inputPos + len);
                    inputPos += chunk.length;
                }
                new Uint8Array(memory.buffer, ptr, chunk.length).set(chunk);
                total += chunk.length;
            }
            view.setUint32(nread, total, true);
            return 0;
        },
        path_open(dirFd, dirFlags, path, pathLen, oflags, rightsBase, rightsInheriting, fdFlags, fdOut) {
            const name = pathAt(path, pathLen);
            if (dirFd !== 3) return 8; // EBADF
            if (oflags & 8) files.set(name, new Uint8Array(0)); // trunc (and creat)
            else if (!files.has(name)) return 44; // ENOENT
            open.set(nextFd, { path: name, pos: 0 });
            new DataView(memory.buffer).setUint32(fdOut, nextFd++, true);
            return 0;
        },
        fd_close(fd) {
            return open.delete(fd) ? 0 : 8;
        },
        path_unlink_file(dirFd, path, pathLen) {
            return files.delete(pathAt(path, pathLen)) ? 0 : 44;
        },
        clock_time_get(id, precision, time) {
            // 0: the wall clock; otherwise monotonic (both in nanoseconds).
            const ms = id === 0 ? Date.now() : performance.now();
            new DataView(memory.buffer).setBigUint64(time, BigInt(Math.round(ms * 1e6)), true);
            return 0;
        },
        poll_oneoff(subscriptions, events, count, happened) {
            // Programs only wait for a time from now on the monotonic clock.
            const view = new DataView(memory.buffer);
            if (count !== 1 || view.getUint8(subscriptions + 8) !== 0) return 58; // ENOTSUP
            const end = performance.now() + Number(view.getBigUint64(subscriptions + 24, true)) / 1e6;
            while (performance.now() < end) {}
            new Uint8Array(memory.buffer, events, 32).fill(0);
            view.setUint32(happened, 1, true);
            return 0;
        },
        args_sizes_get(argc, bufSize) {
            const view = new DataView(memory.buffer);
            view.setUint32(argc, argv.length, true);
            view.setUint32(bufSize, argv.reduce((n, a) => n + a.length, 0), true);
            return 0;
        },
        args_get(ptrs, buf) {
            const view = new DataView(memory.buffer);
            for (const [i, a] of argv.entries()) {
                view.setUint32(ptrs + 4 * i, buf, true);
                new Uint8Array(memory.buffer, buf, a.length).set(a);
                buf += a.length;
            }
            return 0;
        },
        fd_write(fd, iovs, iovsLen, nwritten) {
            const view = new DataView(memory.buffer);
            const file = open.get(fd);
            let total = 0;
            for (let i = 0; i < iovsLen; i++) {
                const ptr = view.getUint32(iovs + 8 * i, true);
                const len = view.getUint32(iovs + 8 * i + 4, true);
                const bytes = new Uint8Array(memory.buffer, ptr, len);
                if (file) {
                    const old = files.get(file.path);
                    const grown = new Uint8Array(Math.max(old.length, file.pos + len));
                    grown.set(old);
                    grown.set(bytes, file.pos);
                    files.set(file.path, grown);
                    file.pos += len;
                } else {
                    write(fd, decoder.decode(bytes));
                }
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
