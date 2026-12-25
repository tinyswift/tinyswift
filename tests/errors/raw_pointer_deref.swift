// expect-error: 3:18: value of type 'UnsafeMutableRawPointer' has no member 'pointee'
@_extern(c) func handle() -> UnsafeMutableRawPointer
let x = handle().pointee
