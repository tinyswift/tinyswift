struct K: ~Copyable {
    func f() {
        discard self
    }
    deinit {}
}
// expect-error: 3:9: 'discard self' can only appear in a consuming method
