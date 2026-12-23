func g(_ x: Int8) {}
func g(_ x: Int16) {}
g("a")
// expect-error: 3:1: no exact matches in call to 'g'
