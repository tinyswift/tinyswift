// expect-error: 3:14: generic methods are not supported yet
struct Box {
    func get<T>(_ x: T) -> T {
        return x
    }
}
