struct Point: CustomStringConvertible {
    var x: Int
    var y: Int
    var description: String { "(\(x), \(y))" }
}

struct Tag: CustomStringConvertible {
    var description: String
}

final class Node: CustomStringConvertible {
    var name: String
    init(name: String) { self.name = name }
    var description: String { "Node<\(name)>" }
}

enum Color { case red, green }

func greet(_ who: String) -> String {
    return "Hello, " + who + "!"
}

let a = "alpha"
var b = a
b += "-beta"
print(a, b)
print(greet("world"))
let n = 42
let pi = 3.25
let f: Float = 0.5
let ok = true
let u: UInt8 = 200
let neg: Int16 = -7
let s = "n=\(n) pi=\(pi) f=\(f) ok=\(ok) u=\(u) neg=\(neg) min=\(Int.min)"
print(s)
var log = ""
for i in 0..<5 {
    log += "\(i),"
}
print(log)
print(log.isEmpty, "".isEmpty)
let words = ["pear", "apple", "fig"]
print(words)
let lo: String = "a"
let hi: String = "b"
let ab: String = "ab"
let abc: String = "abc"
print(words[1] < words[0], words[0] < words[2], hi > lo, abc <= abc, ab >= abc, ab < abc)
print("x" == "x", a == b, a != b)
let p = Point(x: 1, y: -2)
print(p)
print("point: \(p)")
print([p, Point(x: 3, y: 4)])
let t = Tag(description: "tagged")
print(t, "\(t)!")
let node = Node(name: "root")
print(node, "\(node)")
let opt: String? = "maybe"
let none: String? = nil
print(String(describing: opt), String(describing: none))
let pair: (String?, String?) = (opt, none)
print(pair)
print("quote \"inner\" tab\tend")
print(["a\"b", "c\\d", "new\nline"])
let tuple = (name: "t", count: 2)
print(tuple)
let c = Color.green
print("color \(c) \([c])")
var acc = ""
for w in words {
    acc = acc + w + " "
}
print(acc + "done")
print("nested \("inner \(n + 1)")")
var big = ""
for _ in 0..<2000 {
    big += "xy"
}
print(big == big + "", big < big + "z")

struct Person {
    var name: String
    var nick: String?
}
final class Box {
    var label: String
    init(label: String) { self.label = label }
}
var people = [Person(name: "Ann", nick: nil), Person(name: "Bob", nick: "B")]
people[0].name += " Smith"
people.append(Person(name: "Cy", nick: "\(people.count)"))
print(people)
let box = Box(label: "first")
box.label = box.label + " second"
box.label += " third"
print(box.label)
func kind(_ s: String) -> String {
    switch s {
    case "alpha":
        return "greek"
    case "":
        return "empty"
    default:
        return "other(\(s))"
    }
}
print(kind(a), kind(""), kind(b))
