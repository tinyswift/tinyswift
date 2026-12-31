// expect-error: 2:35: enum cases require explicit raw values when the raw type is not expressible by integer or string literal
enum A: Character { case a = "a", b }
