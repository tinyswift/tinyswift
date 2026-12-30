// expect-error: 3:6: expected identifier in function declaration
// `=` is no operator that can be declared.
func =(_ a: Int, _ b: Int) -> Int { a }
