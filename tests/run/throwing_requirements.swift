// Throwing protocol requirements: met by throwing or non-throwing methods,
// and called through generics and `any` values.
struct BadInput: Error {}
protocol Loader {
    func load(_ name: String) throws -> String
}
struct Disk: Loader {
    func load(_ name: String) throws -> String {
        if name.isEmpty { throw BadInput() }
        return "data:" + name
    }
}
struct Memory: Loader {
    func load(_ name: String) -> String { return "mem:" + name }
}
func use(_ l: some Loader) {
    do {
        print(try l.load("a"))
        print(try l.load(""))
    } catch {
        print("load failed")
    }
}
use(Disk())
use(Memory())
let loaders: [any Loader] = [Disk(), Memory()]
for l in loaders {
    print((try? l.load("")) ?? "none")
}
print(Memory().load("direct"))
protocol Parsed {
    init(text: String) throws
    var text: String { get }
}
struct Word: Parsed {
    var text: String
    init(text: String) throws {
        if text.isEmpty { throw BadInput() }
        self.text = text
    }
}
struct Loose: Parsed {
    var text: String
    init(text: String) { self.text = "<" + text + ">" }
}
let parsed: [any Parsed] = [try Word(text: "w"), Loose(text: "l")]
for p in parsed { print(p.text) }
print((try? Word(text: ""))?.text ?? "empty word")
