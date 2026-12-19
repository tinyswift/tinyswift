// flags: --no-alloc
// expect-error: 4:9: 'uppercased' allocates memory
let s = "abc"
let u = s.uppercased()
