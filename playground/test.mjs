// Checks the playground engine under Node: the compiler built for Wasm
// compiles every run test, and the programs print what they should.
// Usage: node test.mjs path/to/tinyswift_playground.wasm
import { readFile, readdir } from "node:fs/promises";
import { join } from "node:path";
import process from "node:process";
import { Compiler, run } from "./web/tinyswift.js";

const compiler = await Compiler.load(await readFile(process.argv[2]));
const dir = new URL("../tests/run/", import.meta.url).pathname;
let failures = 0;
let count = 0;
for (const name of (await readdir(dir)).filter((n) => n.endsWith(".swift")).sort()) {
    const src = await readFile(join(dir, name), "utf8");
    if (src.includes("// flags:")) continue;
    count++;
    const expected = await readFile(join(dir, name.replace(/\.swift$/, ".out")), "utf8").catch(() => "");
    const trap = /\/\/ expect-trap: (.*)/.exec(src)?.[1];
    const result = compiler.compile(src, name);
    if (!result.ok) {
        console.log(`FAIL ${name}: compile error\n${result.error}`);
        failures++;
        continue;
    }
    let stdout = "";
    let stderr = "";
    // `name.in` is the program's standard input, `// args:` its arguments.
    const stdin = await readFile(join(dir, name.replace(/\.swift$/, ".in")), "utf8").catch(() => "");
    const args = /\/\/ args: (.*)/.exec(src)?.[1].split(" ") ?? [];
    const write = (fd, text) => (fd === 1 ? (stdout += text) : (stderr += text));
    const code = await run(result.wasm, write, { stdin, args });
    const trapped = trap !== undefined ? code === 134 && stderr.includes(trap) : code === 0;
    if (!trapped || stdout !== expected) {
        console.log(`FAIL ${name}: status ${code}\n${stderr}\n--- expected\n${expected}--- actual\n${stdout}`);
        failures++;
    }
}
const messy = compiler.format("func f(x:Int)->Int{\nreturn x*2\n}\n");
if (!messy.ok || messy.text !== "func f(x: Int) -> Int {\n    return x * 2\n}\n") {
    console.log(`FAIL: format gave ${JSON.stringify(messy)}`);
    failures++;
}
const bad = compiler.compile("let x: Int = \"no\"\n");
if (bad.ok || !bad.error.includes("error:")) {
    console.log("FAIL: a type error should come back as a message");
    failures++;
}
console.log(`${count - failures} of ${count} programs ok`);
process.exitCode = failures ? 1 : 0;
