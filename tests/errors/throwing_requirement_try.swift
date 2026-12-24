// expect-error: 10:7: call can throw but is not marked with 'try'
struct BadInput: Error {}
protocol Loader {
    func load(_ name: String) throws -> String
}
struct Disk: Loader {
    func load(_ name: String) throws -> String { throw BadInput() }
}
let l: any Loader = Disk()
print(l.load("a"))
