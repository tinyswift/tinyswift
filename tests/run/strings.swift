// Heap strings: concatenation, interpolation anywhere, comparison, members.

let greeting = "Hello"
let name = "tinyswift"
let message = greeting + ", " + name + "!"
print(message)
print(message.count, message.isEmpty, "".isEmpty, "".count)

var s = ""
for i in 1...5 {
    s += String(i)
    s = s + "-"
}
print(s)

let x = 42
let pi = 3.25
let line = "x = \(x), pi = \(pi), sum = \(Double(x) + pi), ok = \(x > 40)"
print(line)
print("nested: \("inner \(x * 2)")")

struct Person {
    var first: String
    var last: String
    var age: Int

    var fullName: String { first + " " + last }

    func describe() -> String {
        return "\(fullName) (\(age))"
    }

    mutating func rename(_ newFirst: String) {
        first = newFirst
    }
}

var p = Person(first: "Ada", last: "Lovelace", age: 36)
print(p)
print(p.describe())
p.rename("Augusta " + p.first)
print(p.fullName, p.first.count)
let people = (p, Person(first: "Alan", last: "Turing", age: 41))
print(people.1.describe())

func shout(_ text: String) -> String {
    return text.uppercased() + "!"
}
print(shout("hey"), "MiXeD".lowercased())
print("swift".hasPrefix("sw"), "swift".hasSuffix("ift"), "swift".hasPrefix("ift"))
print("apple" < "banana", "apple" == "app" + "le", "a" != "b", "Zebra" < "apple")
print(String(repeating: "ab", count: 3), String(describing: p.age), String(3.5), String(true))

enum Token {
    case word(String)
    case number(Int)
    case end
}

func render(_ t: Token) -> String {
    switch t {
    case .word(let w) where w.count > 3:
        return "long word " + w
    case .word(let w):
        return "word " + w
    case .number(let n):
        return "number \(n)"
    case .end:
        return "end"
    }
}
print(render(Token.word("hi")), render(Token.word("hello")), render(.number(7)), render(.end))

var maybe: String? = nil
print(maybe ?? "none")
maybe = "some" + "thing"
if let m = maybe, m.count > 3 {
    print("got \(m)")
}
print(maybe!, maybe?.count ?? 0)

func joined(_ n: Int) -> String {
    var out = ""
    var i = 0
    while i < n {
        if i > 0 { out += "," }
        out += "\(i)"
        i += 1
    }
    return out
}
print(joined(10))

var words = "start"
outer: for i in 0..<3 {
    for j in 0..<3 {
        let piece = "<\(i)\(j)>"
        if j == 2 { continue outer }
        if i == 2 { break outer }
        words += piece
    }
}
print(words)

enum Color: String {
    case red = "r", green = "g"
}
print(Color.red.rawValue + Color.green.rawValue, Color(rawValue: "g")!)
print("tab\tquote\"", ("a", "b\"c"))
