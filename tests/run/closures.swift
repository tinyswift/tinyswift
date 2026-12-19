func makeCounter() -> () -> Int {
    var count = 0
    return {
        count += 1
        return count
    }
}

func apply(_ f: (Int) -> Int, to x: Int) -> Int {
    return f(x)
}

func twice(_ x: Int) -> Int { x * 2 }

let c = makeCounter()
print(c(), c(), c())
let c2 = makeCounter()
print(c2())
print(apply({ $0 + 10 }, to: 5))
print(apply({ x in x * x }, to: 7))
let offset = 100
print(apply(twice, to: 21))
let add: (Int, Int) -> Int = { a, b in a + b + offset }
print(add(1, 2))
func test() {
    var total = 0
    let name = "sum"
    let addTo = { (n: Int) in
        total += n
    }
    addTo(5)
    addTo(7)
    print(name, total)
    let greet = { (who: String) -> String in "hello " + who + " from " + name }
    print(greet("ada"))
    var fs: [() -> Int] = []
    for i in 0..<3 {
        fs.append { i * 10 }
    }
    print(fs[2](), fs.count)
    print(greet)
}
test()

struct Person {
    var name: String
    var age: Int
}

let nums = [5, 3, 8, 1, 9, 2]
print(nums.map { $0 * 2 })
print(nums.filter { $0 % 2 == 0 })
print(nums.reduce(0) { $0 + $1 })
print(nums.reduce(0, { acc, x in acc > x ? acc : x }))
print(nums.sorted { $0 > $1 })
print(nums.sorted(by: { a, b in a < b }))
print(nums.contains { $0 > 8 }, nums.contains(where: { $0 > 9 }))
print(nums.first { $0 > 4 } ?? -1, nums.first(where: { $0 > 100 }) ?? -1)
print(nums.firstIndex { $0 == 8 } ?? -1)
print(nums.allSatisfy { $0 > 0 })
nums.forEach { print($0, terminator: " ") }
print()
let words = ["kiwi", "apple", "fig", "banana"]
print(words.map { $0.count })
print(words.sorted { $0.count < $1.count })
print(words.map { w in w.uppercased() }.joined(separator: "-"))
let strs = ["1", "x", "3"]
print(strs.compactMap { s -> String? in s == "x" ? nil : s + "!" })
var people = [Person(name: "Ann", age: 31), Person(name: "Bo", age: 25), Person(name: "Cy", age: 40)]
people.sort { $0.age < $1.age }
print(people.map { $0.name })
people.removeAll { $0.age > 35 }
print(people.count, people[0].name)
var ws = words
ws.sort(by: { $0 > $1 })
print(ws, words)
let total = people.map { $0.age }.reduce(0) { $0 + $1 }
print(total)

class Button {
    let title: String
    var onTap: (() -> Void)?
    var taps = 0
    init(title: String) {
        self.title = title
    }
    func tap() {
        taps += 1
        if let f = onTap {
            f()
        }
    }
    func install() {
        onTap = { print("tapped", self.title, self.taps) }
    }
    deinit {
        print("deinit", title)
    }
}

struct Validator {
    var check: (Int) -> Bool
    var label: String
    func run(_ x: Int) -> String {
        return label + ": " + (check(x) ? "ok" : "bad")
    }
}

func makeAccumulator(start: Int) -> (Int) -> Int {
    var sum = start
    let log = { (msg: String) in print("log", msg, sum) }
    return { x in
        sum += x
        log("added")
        return sum
    }
}

func compose(_ f: @escaping (Int) -> Int, _ g: @escaping (Int) -> Int) -> (Int) -> Int {
    return { x in g(f(x)) }
}

func demo() {
    let b = Button(title: "ok")
    b.onTap = { print("plain tap") }
    b.tap()
    let v = Validator(check: { $0 > 0 }, label: "positive")
    print(v.run(5), v.run(-1))
    print(v.check(3))
    let acc = makeAccumulator(start: 10)
    print(acc(5))
    print(acc(1))
    let inc = { (x: Int) in x + 1 }
    let dbl = { (x: Int) in x * 2 }
    print(compose(inc, dbl)(3), compose(dbl, inc)(3))
    var counter = 0
    let bump = {
        counter += 1
        let inner = { counter *= 10 }
        inner()
    }
    bump()
    bump()
    print(counter)
    var p = (1, 2)
    let swap = { p = (p.1, p.0) }
    swap()
    print(p)
}
demo()

func lifetimes() {
    let b = Button(title: "cycle-free")
    b.onTap = { print("tap without self") }
    b.tap()
}
lifetimes()
print("end")
