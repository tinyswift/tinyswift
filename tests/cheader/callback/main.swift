// C function pointers: top-level Swift functions passed to C, which
// calls them back.
@_extern(c)
func apply_twice(_ f: @convention(c) (Int64) -> Int64, _ x: Int64) -> Int64
@_extern(c)
func each(_ n: Int64, _ visit: @convention(c) (UnsafeMutableRawPointer?, Int64) -> Void, _ ctx: UnsafeMutableRawPointer)
@_extern(c)
func integrate(_ f: @convention(c) (Double) -> Double, _ a: Double, _ b: Double, _ steps: Int32) -> Double
@_extern(c)
func qsort(
    _ base: UnsafeMutableRawPointer, _ count: Int, _ width: Int,
    _ compare: @convention(c) (UnsafeRawPointer?, UnsafeRawPointer?) -> Int32
)

func triple(_ x: Int64) -> Int64 {
    return x * 3
}

func addSquare(_ ctx: UnsafeMutableRawPointer?, _ i: Int64) {
    ctx!.assumingMemoryBound(to: Int64.self).pointee += i * i
}

func square(_ x: Double) -> Double {
    return x * x
}

func descending(_ a: UnsafeRawPointer?, _ b: UnsafeRawPointer?) -> Int32 {
    let x = a!.assumingMemoryBound(to: Int.self).pointee
    let y = b!.assumingMemoryBound(to: Int.self).pointee
    return x < y ? 1 : (x > y ? -1 : 0)
}

print(apply_twice(triple, 5))
let total = UnsafeMutablePointer<Int64>.allocate(capacity: 1)
total.pointee = 0
each(4, addSquare, UnsafeMutableRawPointer(total))
print(total.pointee)
total.deallocate()
let area = integrate(square, 0, 3, 1000)
print(area > 8.99 && area < 9.01)
let xs = UnsafeMutablePointer<Int>.allocate(capacity: 5)
for (i, v) in [3, 9, 1, 7, 5].enumerated() {
    xs[i] = v
}
qsort(UnsafeMutableRawPointer(xs), 5, 8, descending)
print(xs[0], xs[1], xs[2], xs[3], xs[4])
xs.deallocate()
// Closures that capture nothing work too.
print(apply_twice({ x in x + 1 }, 5))
let ys = UnsafeMutablePointer<Int>.allocate(capacity: 4)
for (i, v) in [4, 2, 8, 6].enumerated() {
    ys[i] = v
}
qsort(UnsafeMutableRawPointer(ys), 4, 8) { a, b in
    let x = a!.assumingMemoryBound(to: Int.self).pointee
    let y = b!.assumingMemoryBound(to: Int.self).pointee
    return x < y ? -1 : (x > y ? 1 : 0)
}
print(ys[0], ys[1], ys[2], ys[3])
ys.deallocate()
