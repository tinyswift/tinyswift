// Extensions of unsafe pointers, and comparing and subtracting them.
struct Point {
    var x = 1
    var y = 2.5
}

extension UnsafeMutablePointer {
    func swapAt(_ i: Int, _ j: Int) {
        let old = self[i]
        self[i] = self[j]
        self[j] = old
    }

    static func filled(_ value: Pointee, count: Int) -> UnsafeMutablePointer<Pointee> {
        let p = UnsafeMutablePointer<Pointee>.allocate(capacity: count)
        p.initialize(repeating: value, count: count)
        return p
    }

    var next: UnsafeMutablePointer<Pointee> { self + 1 }
}

extension UnsafeMutablePointer where Pointee == Int {
    func bump(by n: Int = 1) { pointee += n }
}

extension UnsafePointer where Pointee: BinaryInteger {
    func sum(_ count: Int) -> Pointee {
        var total: Pointee = 0
        for i in 0..<count { total += self[i] }
        return total
    }
}

var v = 1
withUnsafeMutablePointer(to: &v) { $0.bump() }
withUnsafeMutablePointer(to: &v) { p in
    p.bump(by: 5)
    p.pointee *= 2
}
print(v)

var point = Point()
let y = withUnsafeMutablePointer(to: &point) { p -> Double in
    p.pointee.x += 4
    return p.pointee.y
}
print(y, point.x, withUnsafePointer(to: point) { $0.pointee.x }, withUnsafePointer(to: &v) { $0.pointee })

let p = UnsafeMutablePointer<Int>.allocate(capacity: 3)
p.initialize(repeating: 0, count: 3)
for i in 0..<3 { p[i] = i * 10 }
p.swapAt(0, 2)
print(p[0], p.next.pointee, p.next.next.pointee, UnsafePointer(p).sum(3))
let end = p + 3
print(end - p, p < end, p >= end, p <= p, end > p)
var at = p
while at < end {
    at.bump()
    at += 1
}
print(p[0], p[1], p[2], at == end)
let first = UnsafePointer(p)
print(first.sum(2), first + 3 - first, p.distance(to: end))
p.deinitialize(count: 3)
p.deallocate()

let filled = UnsafeMutablePointer<Double>.filled(1.5, count: 2)
print(filled[0] + filled[1])
filled.deallocate()
