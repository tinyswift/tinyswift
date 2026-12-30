// expect-trap: alignment is not a power of two
let p = UnsafeMutableRawPointer.allocate(byteCount: 64, alignment: 32)
p.deallocate()
print("aligned")
let q = UnsafeMutableRawPointer.allocate(byteCount: 64, alignment: 19)
q.deallocate()
print("not reached")
