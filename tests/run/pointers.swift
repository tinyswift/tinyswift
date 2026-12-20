// Unsafe pointers: manual memory, typed by their pointee.
let p = UnsafeMutablePointer<Int>.allocate(capacity: 4)
p.initialize(repeating: 0, count: 4)
p.pointee = 10
p[1] = 20
(p + 2).pointee = 30
p.advanced(by: 3).pointee = p[0] + p[1]
p[1] += 5
var sum = 0
for i in 0..<4 {
    sum += p[i]
}
print(sum, p.pointee, p[1], p[3])

let view: UnsafePointer<Int> = UnsafePointer(p)
print(view[2], view == UnsafePointer(p), view + 1 == UnsafePointer(p))
let back = UnsafeMutablePointer(mutating: view + 1)
back.pointee = -1
print(p[1], (p + 3 - 1).pointee)
p.deallocate()

let bytes: UnsafeMutablePointer<UInt8> = .allocate(capacity: 3)
bytes.initialize(to: 255)
bytes[1] = bytes[0] &+ 2
bytes[2] = UInt8(truncatingIfNeeded: 300)
print(bytes[0], bytes[1], bytes[2])
bytes.deallocate()

func reverse(_ a: UnsafeMutablePointer<Double>, _ n: Int) {
    var i = 0
    var j = n - 1
    while i < j {
        let t = a[i]
        a[i] = a[j]
        a[j] = t
        i += 1
        j -= 1
    }
}

let d = UnsafeMutablePointer<Double>.allocate(capacity: 5)
for i in 0..<5 {
    d[i] = Double(i) * 1.5
}
reverse(d, 5)
print(d[0], d[1], d[2], d[3], d[4])
d.deallocate()

let flags = UnsafeMutablePointer<Bool>.allocate(capacity: 2)
flags[0] = true
flags[1] = !flags[0]
print(flags[0], flags[1])
flags.deallocate()
let small = UnsafeMutablePointer<Int16>.allocate(capacity: 1)
small.pointee = -300
print(small.pointee, Int(small.pointee) * 2)
small.deallocate()
