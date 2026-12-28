// expect-error: 6:5: conditional initialization or destruction of noncopyable types is not supported; this variable must be consistently in an initialized or uninitialized state through every code path
struct Bad: Error {}
// Errors thrown before and after all properties are set.
struct File: ~Copyable {
    let path: String
    init(path: String) throws {
        if path.isEmpty { throw Bad() }
        self.path = path
        if path == "x" { throw Bad() }
    }
    deinit { print("closed") }
}
let f = try File(path: "a")
print(f.path)
