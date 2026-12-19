let x = 1
check: if x > 0 {
    continue check
}
// expect-error: 3:14: 'continue' label 'check' does not refer to a loop
