// expect-error: 6:8: type 'Disk' does not conform to protocol 'Loader'
struct BadInput: Error {}
protocol Loader {
    func load(_ name: String) -> String
}
struct Disk: Loader {
    func load(_ name: String) throws -> String {
        throw BadInput()
    }
}
print("x")
