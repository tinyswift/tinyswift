// expect-trap: Precondition failed: must be positive
let n = -1
precondition(n > 0, "must be positive")
