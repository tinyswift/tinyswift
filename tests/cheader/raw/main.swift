@_extern(c) func get_table() -> UnsafeMutableRawPointer
@_extern(c) func get_origin() -> UnsafeRawPointer
@_extern(c) func fill_bytes(_ dst: UnsafeMutableRawPointer, _ n: Int64, _ v: Int64)
@_extern(c) func sum_i32(_ p: UnsafeRawPointer, _ n: Int64) -> Int64

struct Pt {
    var x: Double
    var y: Double
}

let t = get_table().assumingMemoryBound(to: Int32.self)
print(t[0], t[3])
t[1] = 25
print(sum_i32(UnsafeRawPointer(t), 4))
let o = get_origin().assumingMemoryBound(to: Pt.self)
print(o.pointee.x, o.pointee.y)
let buf = UnsafeMutablePointer<UInt8>.allocate(capacity: 4)
fill_bytes(UnsafeMutableRawPointer(buf), 4, 7)
print(buf[0], buf[3])
let xs = UnsafeMutablePointer<Int32>.allocate(capacity: 3)
xs[0] = 1
xs[1] = 2
xs[2] = 3
print(sum_i32(UnsafeRawPointer(xs), 3))
print(UnsafeMutableRawPointer(bitPattern: 0) == nil, UnsafeRawPointer(bitPattern: 64) == nil)
buf.deallocate()
xs.deallocate()
