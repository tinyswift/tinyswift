// flags: --no-alloc
// expect-error: 3:24: a dictionary literal allocates memory
let d: [String: Int] = [:]
