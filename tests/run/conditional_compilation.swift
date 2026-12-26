// `#if` picks whole declarations, statements, members and `.member` lines.
#if canImport(Foundation)
import Foundation
#endif

#if os(WASI)
let known = true
#elseif os(Linux) || os(macOS)
let known = true
#else
let known = false
#endif

#if arch(wasm32) && os(Linux)
let impossible: Int = "unchecked"
#endif

struct Log {
    var lines: [String] = []

    #if swift(>=5.9)
    mutating func add(_ s: String) {
        lines.append("new: " + s)
    }
    #else
    mutating func add(_ s: String) {
        lines.append("old: " + s)
    }
    #endif
}

func level() -> Int {
    #if NOT_DEFINED
    return 1
    #elseif compiler(<5.0)
    return 2
    #else
    #if true
    return 3
    #else
    return 4
    #endif
    #endif
}

var log = Log()
log.add("a")
#if !NOT_DEFINED
log.add("b")
#endif
print(known, level(), log.lines)

let shouted = ["x", "yy", "zzz"]
    .filter { $0.count > 1 }
#if NOT_DEFINED
    .map { _ in "?" }
#else
    .map { $0.uppercased() }
#endif
print(shouted)
