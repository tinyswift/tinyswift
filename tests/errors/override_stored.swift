class A {
    var x = 1
}
class B: A {
    var x = 2
}
// expect-error: 5:5: cannot override with a stored property 'x'
