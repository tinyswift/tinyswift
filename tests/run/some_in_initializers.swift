// `some P` as the type of a parameter of an initializer or a subscript.
struct Words {
    let words: [String]
    var asked = 0

    init(_ text: some StringProtocol) {
        let parts = text.split(separator: " ")
        words = parts.map { String($0) }
    }

    init?(first count: Int, of all: some Sequence<String>) {
        if count < 1 {
            return nil
        }
        words = Array(all.prefix(count))
    }

    init(_ a: some CustomStringConvertible, and b: some CustomStringConvertible) {
        words = [a.description, b.description]
    }

    subscript(_ i: some BinaryInteger) -> String {
        words[Int(i)]
    }

    subscript(all indices: some Sequence<Int>) -> [String] {
        get { indices.map { words[$0] } }
        set { asked += newValue.count }
    }
}

final class Box<Value> {
    let value: Value
    let note: String

    init(_ value: Value, note: some CustomStringConvertible) {
        self.value = value
        self.note = "\(note)!"
    }
}

let text = "the cat sat"
print(Words(text).words, Words(text.dropFirst(4)).words)
print(Words(first: 2, of: ["a", "b", "c"])?.words ?? [], Words(first: 0, of: Set(["a"])) == nil)
print(Words(1, and: 2.5).words)
var words = Words(text)
print(words[UInt8(1)], words[2], words[all: [0, 2]], words[all: 1..<3])
words[all: [1]] = ["dog", "cow"]
print(words.asked)
let box = Box([1, 2], note: 7)
print(box.value, box.note)
