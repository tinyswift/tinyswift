// Buffer pointers to the elements of arrays, to values and to raw memory.
struct Point {
    var x: Int32
    var y: Int32
}

struct Stop: Error {}

// Reading.
let numbers = [3, 1, 4, 1, 5]
let sum = numbers.withUnsafeBufferPointer { b in
    var n = 0
    for i in 0..<b.count {
        n += b[i]
    }
    return n
}
print(sum)
numbers.withUnsafeBufferPointer { b in
    print(b.count, b.isEmpty, b.first!, b.last!, b.startIndex, b.endIndex)
    print(b.baseAddress![2], b.baseAddress!.pointee, (b.baseAddress! + 4).pointee)
    print(b.map { $0 * 2 }, b.reduce(0, +), b.max()!, b.contains(4), b.firstIndex(of: 4)!)
    print(Array(b), Array(b[1..<3]), b.sorted())
    for (i, x) in b.enumerated() where i > 2 {
        print(i, x)
    }
    let part = UnsafeBufferPointer(rebasing: b[2...])
    print(part.count, part[0], Array(part))
}

// Writing.
var values = [5, 2, 9, 7]
values.withUnsafeMutableBufferPointer { b in
    b[0] = 50
    b[1] += 1
    b.baseAddress![3] = 70
    b.swapAt(0, 2)
}
print(values)
let largest = values.withUnsafeMutableBufferPointer { b -> Int in
    b.sort()
    return b[b.count - 1]
}
print(largest, values)
values.withUnsafeMutableBufferPointer { $0.update(repeating: 1) }
print(values)
var points = [Point(x: 1, y: 2), Point(x: 3, y: 4)]
points.withUnsafeMutableBufferPointer { b in
    b[1].y = 40
    b[0] = Point(x: 10, y: 20)
}
print(points[0].x, points[0].y, points[1].x, points[1].y)

// What the closure throws reaches the caller, after its changes.
do {
    try values.withUnsafeMutableBufferPointer { b in
        b[2] = 33
        throw Stop()
    }
} catch {
    print("stopped", values)
}

// The bytes of the elements.
let words: [UInt16] = [0x0102, 0x0304]
words.withUnsafeBytes { b in
    print(b.count, Array(b))
    print(b.load(as: UInt16.self), b.load(fromByteOffset: 2, as: UInt16.self))
    print(b.loadUnaligned(fromByteOffset: 1, as: UInt16.self))
    print(b.bindMemory(to: UInt16.self)[1])
}
var bytes: [UInt8] = [1, 2, 3, 4, 5, 6, 7, 8]
bytes.withUnsafeMutableBytes { b in
    b[0] = 100
    b.storeBytes(of: 0x0a0b, toByteOffset: 2, as: UInt16.self)
    b.storeBytes(of: 7, toByteOffset: 4, as: UInt32.self)
}
print(bytes)

// One value.
var number: UInt32 = 0x01020304
withUnsafeBytes(of: number) { print($0.count, Array($0)) }
withUnsafeMutableBytes(of: &number) { $0[3] = 9 }
print(number == 0x09020304)
print(withUnsafeBytes(of: &number) { $0.reduce(0) { $0 + Int($1) } })

// Memory of their own.
let own = UnsafeMutableBufferPointer<Double>.allocate(capacity: 3)
own.initialize(repeating: 0.5)
own[1] = 2.5
print(own.count, Array(own), own.reduce(0, +))
own.deallocate()
let raw = UnsafeMutableRawBufferPointer.allocate(byteCount: 16, alignment: 8)
let ints = raw.initializeMemory(as: Int.self, repeating: 6)
print(raw.count, ints.count, ints[0] + ints[1], raw.load(fromByteOffset: 8, as: Int.self))
raw.copyBytes(from: [1, 0, 0])
print(ints[0], Array(raw.prefix(3)))
raw.deallocate()
let total = withUnsafeTemporaryAllocation(of: Int.self, capacity: 4) { b -> Int in
    b.initialize(repeating: 4)
    b[0] = 1
    return b.reduce(0, +)
}
print(total)

// Empty ones.
let nothing = UnsafeBufferPointer<Int>(start: nil, count: 0)
print(nothing.count, nothing.baseAddress == nil, Array(nothing), nothing)
let none: [Int] = []
print(none.withUnsafeBufferPointer { $0.count })

func added(_ b: UnsafeBufferPointer<Int>) -> Int {
    b.reduce(0, +)
}
func fill(_ b: UnsafeMutableBufferPointer<Int>, with x: Int) {
    for i in b.indices {
        b[i] = x
    }
}
print(numbers.withUnsafeBufferPointer(added))
values.withUnsafeMutableBufferPointer { fill($0, with: 8) }
print(values)
values.withUnsafeMutableBufferPointer { print(added(UnsafeBufferPointer($0))) }
