// expect-error: 3:5: 'self.init' isn't called on all paths before returning from initializer
extension String {
    init(stars n: Int) {
        if n > 0 {
            self = String(repeating: "*", count: n)
        }
    }
}
