// Arrays, text and `&x` where a C pointer is expected, and C's functions on
// memory and text.
import Foundation

func sum(_ p: UnsafePointer<Int>, _ n: Int) -> Int {
    var total = 0
    for i in 0..<n {
        total += p[i]
    }
    return total
}

func bump(_ p: UnsafeMutablePointer<Int>, by k: Int = 1) {
    p.pointee += k
}

func fill(_ p: UnsafeMutablePointer<UInt8>?, count: Int) throws -> Bool {
    guard let p else { return false }
    for i in 0..<count {
        p[i] = UInt8(i)
    }
    return true
}

func first(_ p: UnsafeRawPointer) -> UInt8 {
    return p.load(as: UInt8.self)
}

func length(_ s: UnsafePointer<CChar>?) -> Int {
    guard let s else { return -1 }
    return Int(strlen(s))
}

struct Buffer {
    var bytes = [UInt8](repeating: 9, count: 4)
    var used = 3

    mutating func load() throws -> Bool {
        return try fill(&bytes, count: used)
    }

    static func second(_ p: UnsafePointer<UInt8>) -> UInt8 {
        return p[1]
    }
}

var a = [1, 2, 3]
print(sum(a, a.count), sum(&a, a.count), sum([4, 5], 2))
bump(&a[1])
bump(&a, by: 5)
var n = 1
bump(&n, by: n + 1)
print(a, n)

var b = Buffer()
print(try b.load(), b.bytes, Buffer.second(b.bytes), try fill(nil, count: 2))
print(first([7, 8] as [UInt8]), first("A"), length("héllo"), length(nil), length("a\(n)"))

var x = [UInt8](repeating: 0, count: 24)
memcpy(&x, &a, 24)
print(x[0], x[8], memcmp(x, a, 24))
memset(&x, 1, x.count)
print(x[15], String(cString: [72, 105, 0] as [CChar]))
print(strcmp("a", "b") < 0, strncmp("abc", "abd", 2), atoi(" 42x"), atof("-1.5e2z"), atol("x"))

var q = [3, 1, 2]
qsort(&q, q.count, MemoryLayout<Int>.stride) { l, r in
    Int32(l!.load(as: Int.self) - r!.load(as: Int.self))
}
print(q)

// Raw memory, and pointers into it.
let p = malloc(16)!
memset(p, 1, 16)
(p + 8).storeBytes(of: 7, as: UInt8.self)
var at = p
at += 8
print(p.load(as: UInt8.self), at.load(as: UInt8.self), at - p, at - 8 == p)
free(p)
let s = strdup("abc")!
s[0] = 65
print(String(cString: s), Int(strlen(s)))
free(s)

print(toupper(97), isdigit(50) != 0, INT32_MAX, UINT8_MAX, time(nil) > 0)

// Through a pointer that may be missing.
func set(_ to: UnsafeMutablePointer<Int>?) {
    to?.pointee = 4
    to?[0] += 1
    to!.pointee += 1
}
var y = 1
set(&y)
print(y)
