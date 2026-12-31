// expect-error: 2:12: raw type 'Bool' is not expressible by a string, integer, or floating-point literal
enum Flag: Bool { case on = true, off = false }
