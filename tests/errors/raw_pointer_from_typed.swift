// expect-error: 4:33: cannot convert value of type 'UnsafeMutablePointer<Int>' to 'UnsafeMutableRawPointer' (only raw pointers convert)
@_extern(c) func handle() -> UnsafeMutableRawPointer
let p = UnsafeMutablePointer<Int>.allocate(capacity: 1)
let r = UnsafeMutableRawPointer(p)
