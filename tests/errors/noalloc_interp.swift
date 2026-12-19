// flags: --no-alloc
// expect-error: 4:7: string interpolation allocates memory
let n = 3
print("n = \(n)")
