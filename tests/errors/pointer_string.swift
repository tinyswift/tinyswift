// expect-error: 3:28: cannot convert value of type 'UnsafeMutablePointer<String>' to 'UnsafeRawPointer'
let p: UnsafeMutablePointer<String> = .allocate(capacity: 1)
let raw = UnsafeRawPointer(p)
