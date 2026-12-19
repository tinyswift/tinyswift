struct Person {
    var name: String
    var age: Int
    var boss: Int?

    func nextAge() -> Int {
        return age + 1
    }
}

enum Level: Int {
    case low = 1, mid, high
}

func find(_ n: Int) -> Int? {
    if n > 0 {
        return n * 10
    }
    return nil
}

var a: Int? = 5
var b: Int? = nil
print(a, b)
print(a ?? 0, b ?? -1)
print(a == 5, b == nil, a != nil, a == b)
a = nil
print(a)

if let x = find(3) {
    print("found \(x)")
}
if let x = find(-1) {
    print("found \(x)")
} else {
    print("not found")
}
let maybe = find(2)
if let maybe, maybe > 10 {
    print("shorthand \(maybe)")
}

func describe(_ v: Int?) -> String {
    guard let v = v else {
        return "nothing"
    }
    guard v > 100 else {
        return "small"
    }
    return "big"
}
print(describe(nil), describe(5), describe(500))

var p: Person? = Person(name: "Ana", age: 30, boss: nil)
print(p?.age, p?.nextAge(), p?.boss)
print(p!.name)
p = nil
print(p?.age ?? -1)

print(Level(rawValue: 2), Level(rawValue: 7))
if let l = Level(rawValue: 3) {
    print(l)
}

var counter = 3
while let v = find(counter) {
    print(v, terminator: " ")
    counter -= 1
}
print("")

let s: String? = "hi"
print(s, s!)
let nested: Person? = Person(name: "Bo", age: 2, boss: 7)
print(nested)

// Ternary
let n = 7
print(n > 5 ? "big" : "small", n % 2 == 0 ? 0 : 1)
let o: Int? = n > 5 ? n : nil
print(o)

// Tuples
func minMax(_ a: Int, _ b: Int) -> (min: Int, max: Int) {
    return a < b ? (a, b) : (b, a)
}
let mm = minMax(9, 4)
print(mm, mm.min, mm.1)
let (lo, hi) = minMax(1, 2)
print(lo, hi)
var pair = (1, "one")
pair.0 = 2
print(pair, pair.1)
let point = (x: 1.5, y: -2.0)
print(point.x + point.y)
