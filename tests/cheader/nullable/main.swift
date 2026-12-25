@_extern(c) func maybe(_ ok: Int64) -> UnsafeMutableRawPointer?
@_extern(c) func is_null(_ p: UnsafeRawPointer?) -> Int64
@_extern(c) func read_or(_ p: UnsafeRawPointer?, _ d: Int64) -> Int64

let a = maybe(1)
let b = maybe(0)
print(a == nil, b == nil, is_null(nil))
if let p = a {
    print(read_or(p, 0), read_or(nil, 7))
}
