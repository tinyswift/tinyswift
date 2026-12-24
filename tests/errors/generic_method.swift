// expect-error: 3:14: generic methods in classes are not supported yet
final class Box {
    func get<T>(_ x: T) -> T {
        return x
    }
}
