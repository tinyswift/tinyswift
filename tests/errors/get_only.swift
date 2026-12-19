struct S {
    var x: Int
    var double: Int { x * 2 }
}
var s = S(x: 1)
s.double = 4
// expect-error: 6:3: cannot assign to property: 'double' is a get-only property
