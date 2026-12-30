// Members of typed and raw pointers.
struct Pair {
    var a: Int32
    var b: Int32
}
let p = UnsafeMutablePointer<Int>.allocate(capacity: 4)
p.initialize(repeating: 7, count: 4)
p[1] = 8
p.successor().successor().pointee = 9
print(p.move(), p.successor().pointee, p[2], (p + 3).predecessor().pointee)
let q = UnsafeMutablePointer<Int>.allocate(capacity: 4)
q.initialize(from: p, count: 4)
q.update(from: q + 1, count: 3)
print(q[0], q[1], q[2], q[3])
q.update(from: q, count: 4)
(q + 1).update(from: q, count: 3)
print(q[0], q[1], q[2], q[3])
print(UnsafePointer(p).distance(to: UnsafePointer(p + 3)))
q.moveInitialize(from: p, count: 2)
q.update(repeating: 1, count: 1)
print(q[0], q[1])
p.withMemoryRebound(to: UInt.self, capacity: 4) { print($0[1] + 1) }
let raw = UnsafeMutableRawPointer(q)
raw.storeBytes(of: 0x0102, as: UInt16.self)
raw.storeBytes(of: 5, toByteOffset: 9, as: UInt8.self)
print(raw.load(as: UInt8.self), raw.load(fromByteOffset: 1, as: UInt8.self), raw.load(as: Int.self))
print(raw.loadUnaligned(fromByteOffset: 8, as: UInt16.self), UnsafeRawPointer(raw).load(fromByteOffset: 9, as: UInt8.self))
print(raw.distance(to: raw.advanced(by: 12)))
raw.copyMemory(from: UnsafeRawPointer(p), byteCount: 16)
print(q[0], q[1])
p.deinitialize(count: 4)
p.deallocate()
q.deallocate()

let memory = UnsafeMutableRawPointer.allocate(byteCount: 16, alignment: 8)
let pairs = memory.initializeMemory(as: Pair.self, repeating: Pair(a: 1, b: 2), count: 2)
pairs[1].b = 20
print(pairs[0].a, pairs[1].b, memory.load(fromByteOffset: 12, as: Int32.self))
memory.deallocate()

struct Countdown: Sequence, IteratorProtocol {
    var n: Int
    mutating func next() -> Int? {
        if n == 0 {
            return nil
        }
        n -= 1
        return n + 1
    }
}
let c = Countdown(n: 4)
print(c.elementsEqual([4, 3, 2, 1]), c.starts(with: [4, 3]), Array(c.prefix(2)), Array(c.dropFirst(3)), c.split(separator: 2).count)
