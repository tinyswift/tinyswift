// The methods that a string has as a sequence, on strings that come from
// anywhere.
struct Failed: Error {}

func text(_ ok: Bool) throws -> String {
    if !ok {
        throw Failed()
    }
    return "hello"
}

func twice(_ f: () -> String) -> String {
    return f() + f()
}

let words = ["a": "hello", "b": "world"]
print(words["a"]!.dropFirst(2), words["b"]!.uppercased().dropFirst(2))
print(words["a"]!.replacing("l", with: "L"), words["b"]!.filter { $0 != "o" })
print("x" + words["a"]!.dropFirst(3), words["a"]!.contains("ell"))
print(words["a"]!.map { String($0) }.joined(separator: "-"))
let greeting: String? = "good day"
print(greeting!.prefix(4), greeting!.first!, greeting!.suffix(3))
print(greeting?.dropLast(4) ?? "", greeting!.split(separator: " ").count)
print("\(words.count) words".filter { $0.isLetter })
print(twice { "ab" }.filter { $0 == "a" }, twice { "cd" }.map { $0 == "c" }.count)
print(twice { "xy" }.enumerated().map { "\($0.offset)\($0.element)" })
do {
    print((try text(true)).dropFirst(1))
    print(try text(true).filter { $0 == "l" }, try text(true).sorted().count)
    print((try text(false)).dropFirst(1))
} catch {
    print("failed")
}
