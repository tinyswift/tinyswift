// expect-error: 3:17: type placeholder not allowed here
// `_` needs a value to take its type from.
func twice(_ x: _) -> Int { 2 }
print(twice(1))
