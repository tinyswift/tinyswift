// flags: --no-alloc
// expect-error: 4:1: appending to a string allocates memory
var s = "abc"
s += "d"
