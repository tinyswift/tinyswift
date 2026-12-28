// expect-error: 2:11: trailing 'where' clause in extension of non-generic type 'String'
extension String where Element == Character {
    func f() {}
}
