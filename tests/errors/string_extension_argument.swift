// expect-error: 8:15: cannot convert value of type 'Int' to specified type 'String'
extension String {
    func add(_ s: String) -> String {
        return self + s
    }
}

print("a".add(1))
