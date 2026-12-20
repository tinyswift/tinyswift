// expect-error: 4:1: cannot assign to property: 'pointee' is a get-only property
let p = UnsafeMutablePointer<Int>.allocate(capacity: 1)
let q = UnsafePointer(p)
q.pointee = 3
