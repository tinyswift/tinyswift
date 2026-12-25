// expect-error: 4:33: cannot convert value of type 'UnsafePointer<Int>' to 'UnsafeMutableRawPointer'
let p = UnsafeMutablePointer<Int>.allocate(capacity: 1)
let q = UnsafePointer(p)
let r = UnsafeMutableRawPointer(q)
