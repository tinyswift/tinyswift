// flags: -lc
// swift-flags: -enable-experimental-feature Extern
// C functions whose parameters have no names and take null pointers.
@_extern(c) func atoi(_: UnsafeMutableRawPointer?) -> Int32
@_extern(c) func memchr(_: UnsafeMutableRawPointer?, _: Int32, _ n: Int) -> UnsafeMutableRawPointer?

let digits = UnsafeMutablePointer<UInt8>.allocate(capacity: 3)
digits[0] = 52
digits[1] = 50
digits[2] = 0
let text = UnsafeMutableRawPointer(digits)
print(atoi(text), memchr(text, 51, 3) == nil, memchr(text, 50, 3) != nil)
digits.deallocate()
