// An enum and a struct that hold dictionaries of themselves, printed.
enum Json {
    case number(Double), text(String), list([Json]), object([String: Json])
    subscript(key: String) -> Json? {
        if case .object(let d) = self { return d[key] }
        return nil
    }
}
struct Folder {
    var size: Int
    var inside: [String: Folder]
}
let j: Json = .object(["a": .list([.number(1), .text("x"), .object(["b": .number(2)])])])
print(j["a"]!)
print("\(j)", j["z"] == nil)
let f = Folder(size: 3, inside: ["bin": Folder(size: 1, inside: [:])])
print(f)
print(f.inside["bin"]!.size)
extension Json: Equatable {}
