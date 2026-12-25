// expect-error: 2:8: pointers to 'String' are not supported yet (only to integers, floating point, Bool, pointers and structs of those)
let p: UnsafeMutablePointer<String> = .allocate(capacity: 1)
