// expect-error: 4:5: passing value of type 'Int' to an inout parameter requires explicit '&'
func inc(_ a: inout Int) { a += 1 }
var x = 1
inc(x)
