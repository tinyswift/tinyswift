// flags: --strict-memory-safety
// swift-flags: -strict-memory-safety
// With strict memory safety, every use of an unsafe construct (pointers,
// C functions) is marked with `unsafe`, so it is easy to find in review.

func sumOf(_ values: [Int]) -> Int {
    let n = values.count
    let buffer = unsafe UnsafeMutablePointer<Int>.allocate(capacity: n)
    defer { unsafe buffer.deallocate() }
    for i in 0..<n {
        unsafe buffer[i] = values[i]
    }
    var total = 0
    for i in 0..<n {
        total += unsafe buffer[i]
    }
    return total
}

func swapFirstTwo(_ p: UnsafeMutablePointer<Double>) {
    let first = unsafe p.pointee
    unsafe p.pointee = p[1]
    unsafe p[1] = first
}

// An `@unsafe` function's callers must mark their calls; a `@safe` one
// promises that it uses unsafe code correctly, so its callers need not.
@unsafe
func readThrough(_ p: UnsafeMutablePointer<Int>) -> Int {
    return unsafe p.pointee
}

struct Cursor {
    var position: Int
    @unsafe init(unchecked position: Int) {
        self.position = position
    }
}

@safe
func answer() -> Int {
    let p = unsafe UnsafeMutablePointer<Int>.allocate(capacity: 1)
    unsafe p.initialize(to: 42)
    let v = unsafe readThrough(p)
    unsafe p.deallocate()
    return v
}

print(sumOf([1, 2, 3, 4]))
print(answer())
let cursor = unsafe Cursor(unchecked: 3)
print(cursor.position)
var sum = 0
for unsafe x in [5, 6] {
    sum += x
}
print(sum)

let pair = unsafe UnsafeMutablePointer<Double>.allocate(capacity: 2)
unsafe pair.initialize(repeating: 0, count: 2)
unsafe pair[0] = 1.5
unsafe pair[1] = 2.5
unsafe swapFirstTwo(pair)
print(unsafe pair[0], unsafe pair[1])
unsafe pair.deallocate()

// `unsafe` is still an ordinary name where no expression follows it.
let unsafe = "plain name"
print(unsafe)
