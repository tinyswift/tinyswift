// flags: --no-alloc
// expect-error: 4:9: string concatenation allocates memory
let a = "x"
let b = a + "y"
