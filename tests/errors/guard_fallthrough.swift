func f(_ x: Int) {
    guard x > 0 else {
        print("no")
    }
}
// expect-error: 2:5: 'guard' body must not fall through
