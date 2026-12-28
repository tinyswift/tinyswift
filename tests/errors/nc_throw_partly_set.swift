// expect-error: 6:5: conditional initialization or destruction of noncopyable types is not supported; this variable must be consistently in an initialized or uninitialized state through every code path
struct Bad: Error {}
struct File: ~Copyable {
    let path: String
    let mode: Int
    init(path: String) throws {
        self.path = path
        if path.isEmpty { throw Bad() }
        mode = 1
    }
    deinit { print("closed") }
}
let f = try File(path: "a")
print(f.mode)
