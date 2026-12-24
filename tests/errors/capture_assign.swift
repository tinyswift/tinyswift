var total = 1
let bump = { [total] in
    // expect-error: 4:5: cannot assign to value: 'total' is a 'let' constant
    total += 1
}
bump()
