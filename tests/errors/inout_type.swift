// expect-error: 4:4: inout argument could be set to a value with a type other than 'Int'; use a value declared as type 'Double' instead
func f(_ a: inout Double) {}
var x = 1
f(&x)
