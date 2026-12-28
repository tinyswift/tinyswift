// Appending in place must not be seen through copies of the string.
struct Box {
    var text = "box"
}
class Log {
    var lines: [String] = [""]
    var text = ""
    func add(_ s: String) {
        text += s
        text.append("\n")
    }
}

func grown(_ s: String) -> String {
    var t = s
    t += "!"
    t.append("?")
    return t
}

var a = "ab"
a += "c"
a += "d"
let b = a
a += "e"
a.append("f")
print(a, b, grown(a), grown(b), a, b)
a += a
a += a
a.append(a)
print(a, a.count)

var box = Box()
box.text += "1"
var other = box
box.text += "2"
other.text += "3"
box.text.append(Character("é"))
print(box.text, other.text)

let log = Log()
log.add("one")
let first = log.text
log.add("two")
log.lines[0] += "x"
log.lines[0] += log.text
let kept = log.lines
log.lines[0].append("y")
print(log.text, first, log.lines, kept)

var words: [String: String] = ["k": "v"]
for i in 0..<5 {
    words["k"]! += "\(i)"
    words["n", default: "<"] += "\(i)"
}
print(words["k"]!, words["n"]!)

var maybe: String? = "m"
maybe?.append("n")
maybe?.append("o")
print(maybe ?? "nil")

func add(to s: inout String, _ n: Int) {
    for _ in 0..<n {
        s += "xy"
    }
}
var long = ""
add(to: &long, 300_000)
let half = long
long.append("z")
print(long.utf8.count, half.utf8.count, long == half, long.hasPrefix(half))

var parts = [""]
let inner = {
    parts[0] += "in"
    a = parts[0]
}
inner()
inner()
a += "out"
print(parts, a)
var empty = ""
empty += b
empty += "+"
print(empty, b)
