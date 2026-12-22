func g(_ x: Int8) {}
func g(_ x: Int16) {}
g(1)
// expect-error: 3:1: ambiguous use of 'g'
