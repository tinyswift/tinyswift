// expect-error: 2:31: enum cases require explicit raw values when the raw type is not expressible by integer or string literal
enum A: Bool { case a = true, b }
