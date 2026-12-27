// Changing strings through what extensions of `String` add: subscripts and
// computed properties with setters, and mutating methods, in variables,
// properties, arrays and dictionaries.
extension String {
    subscript(i: Int) -> Character {
        get { return Array(self)[i] }
        set {
            var a = Array(self)
            a[i] = newValue
            self = String(a)
        }
    }

    subscript(r: Range<Int>) -> String {
        get { return String(Array(self)[r.lowerBound..<r.upperBound]) }
        set {
            let a = Array(self)
            self = String(a[0..<r.lowerBound]) + newValue + String(a[r.upperBound..<count])
        }
    }

    var head: String {
        get { return String(prefix(1)) }
        set { self = newValue + String(dropFirst()) }
    }

    mutating func bump() -> Int {
        append(".")
        return count
    }

    static func ten() -> String {
        return Self(10) + Self("a")
    }
}

struct Box {
    var text = "abc"
    var parts = ["k": "v"]
    var list = ["one", "two"]

    mutating func change() {
        text[1] = "Z"
        text.head = "Y"
        parts["k"]?.head = "w"
        list[0].head = "O"
        print(text.bump(), list[1].bump())
    }
}

final class Holder {
    var name = "holder"
}

func shorten(_ s: inout String) {
    s = s[0..<2]
}

var s = "hello"
s[0] = "J"
print(s)
s[1..<3] = "EL"
print(s, s[1..<3], s[4])
s.head = "M"
s.head += "x"
print(s)
shorten(&s)
print(s, String.ten())
var box = Box()
box.change()
print(box.text, box.parts, box.list)
let holder = Holder()
holder.name[0] = "H"
let length = holder.name.bump()
print(holder.name, length)

// Nested types, typed throws and associated types.
protocol Shape {
    associatedtype Unit
    func area() -> Unit
}

extension String: Shape {
    typealias Number = Int

    enum Kind {
        case short, long
    }

    var kind: Kind {
        return count < 3 ? .short : .long
    }

    func area() -> Int {
        return count
    }
}

func areas<T: Shape>(_ t: T, _ other: T.Unit) -> [T.Unit] {
    return [t.area(), other]
}

print(areas("abc", 4))
let kind: String.Kind = .long
let number: String.Number = 3
print(kind, number, "ab".kind)

extension String: Error {}

func check(_ n: Int) throws(String) -> Int {
    if n > 1 {
        throw "too big"
    }
    return n
}

do {
    print(try check(1))
    print(try check(2))
} catch {
    print(error)
}
