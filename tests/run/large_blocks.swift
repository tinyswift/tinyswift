// Large blocks of memory are reused once freed (tests/wasm/large_blocks.swift
// allocates more than a WebAssembly memory can hold).
// Blocks of every size class around the boundaries, in use at once.
var arrays: [[Int]] = []
for count in 120..<400 {
    arrays.append([Int](repeating: count, count: count))
}
arrays.removeAll()
for count in (120..<400).reversed() {
    arrays.append([Int](repeating: count, count: count))
}
var sum = 0
var intact = true
for a in arrays {
    for x in a {
        sum += x
        if x != a.count {
            intact = false
        }
    }
}
print(sum, intact)

var text = ""
for i in 0..<3_000 {
    text += "\(i) "
}
print(text.utf8.count)
