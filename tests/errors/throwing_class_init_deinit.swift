// expect-error: 4:5: initializers of classes with a 'deinit' cannot throw yet
struct Bad: Error {}
final class File {
    init(path: String) throws {
        if path.isEmpty { throw Bad() }
    }
    deinit { print("closed") }
}
print((try? File(path: "")) == nil)
