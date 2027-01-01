// flags: -lc
// `Process` and `Pipe`.
import Foundation

func output(_ path: String, _ arguments: [String], input: String? = nil) throws -> (String, Int32) {
    let p = Process()
    p.executableURL = URL(fileURLWithPath: path)
    p.arguments = arguments
    let out = Pipe()
    p.standardOutput = out
    let into = Pipe()
    if input != nil {
        p.standardInput = into
    }
    try p.run()
    if let input {
        into.fileHandleForWriting.write(Data(input.utf8))
        into.fileHandleForWriting.closeFile()
    }
    let data = out.fileHandleForReading.readDataToEndOfFile()
    p.waitUntilExit()
    return (String(decoding: data, as: UTF8.self), p.terminationStatus)
}

print(try output("/bin/echo", ["hello", "two words"]))
print(try output("/bin/cat", [], input: "one\ntwo\n"))
print(try output("/bin/sh", ["-c", "echo $0 $#; exit 3", "a", "b"]))

// Its environment, its directory, and both streams in one pipe.
let p = Process()
p.executableURL = URL(fileURLWithPath: "/bin/sh")
p.arguments = ["-c", "echo \"$COLOR\"; pwd; echo oops >&2"]
p.environment = ["COLOR": "red"]
p.currentDirectoryURL = URL(fileURLWithPath: "/")
let both = Pipe()
p.standardOutput = both
p.standardError = both
print("before")
try p.run()
print(String(decoding: both.fileHandleForReading.readDataToEndOfFile(), as: UTF8.self), terminator: "")
p.waitUntilExit()
print(p.isRunning, p.terminationStatus, p.terminationReason == .exit)

// One that has to be stopped, and one that is not there.
let sleeper = try Process.run(URL(fileURLWithPath: "/bin/sleep"), arguments: ["60"])
print(sleeper.isRunning)
sleeper.terminate()
sleeper.waitUntilExit()
print(sleeper.terminationReason == .uncaughtSignal, sleeper.terminationStatus)
do {
    _ = try output("/bin/no-such-program", [])
} catch {
    print("no such program")
}
