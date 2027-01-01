// flags: -lc
// Text from C, and what `ProcessInfo` says.
import Foundation

let word = "héllo"
word.withCString { p in
    print(String(cString: p), p[0], String(validatingCString: p) ?? "invalid")
}
let bad: [CChar] = [65, -1, 66, 0]
bad.withUnsafeBufferPointer { b in
    print(String(validatingCString: b.baseAddress!) ?? "invalid")
}
let info = ProcessInfo.processInfo
print(info.activeProcessorCount > 0, info.arguments.count == CommandLine.arguments.count, info.processIdentifier > 0, info.systemUptime > 0)
print(info.environment["PATH"] != nil, info.environment["TINYSWIFT_NO_SUCH_NAME"] ?? "not set")
