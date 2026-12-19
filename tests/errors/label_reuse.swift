a: for i in 0..<3 {
    a: for j in 0..<3 {
        print(i, j)
    }
}
// expect-error: 2:5: label 'a' cannot be reused on an inner statement
