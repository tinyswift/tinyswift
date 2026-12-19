// expect-error: 4:6: '&' used with non-inout argument of type 'Int'
func show(_ a: Int) {}
var x = 1
show(&x)
