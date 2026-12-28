// `@autoclosure`: the argument is evaluated when the function wants it.
struct Log {
    var on = false
    var lines: [String] = []

    mutating func add(_ text: @autoclosure () -> String, times: Int = 1) {
        if on {
            for _ in 0..<times {
                lines.append(text())
            }
        }
    }
}

var log = Log()
var made = 0
func line() -> String {
    made += 1
    return "line \(made)"
}
log.add(line())
log.on = true
log.add(line(), times: 2)
log.add("a" + "b")
print(log.lines, made)

func check(_ condition: @autoclosure () -> Bool, _ message: @autoclosure () -> String = "no message") {
    if !condition() {
        print("failed: \(message())")
    }
}
check(1 < 2, line())
check(1 > 2)
check(made > 2, "made \(made)")

func pick<T>(_ value: T?, _ other: @autoclosure () throws -> T) rethrows -> T {
    if let value {
        return value
    }
    return try other()
}
print(pick(nil, 3), pick(4, made + 1), pick(nil as String?, line()))

struct Missing: Error {}
func fetch() throws -> Int {
    throw Missing()
}
do {
    print(try pick(1, try fetch()))
    print(try pick(nil, try fetch()))
} catch {
    print("missing")
}

class Lazy {
    let make: () -> Int
    init(_ make: @autoclosure @escaping () -> Int) {
        self.make = make
    }
}
class LazyToo: Lazy {}
var n = 5
let later = LazyToo(n * 2)
n = 7
print(later.make())

func outer() {
    var k = 1
    func next() -> Int {
        k += 1
        return k
    }
    func twice(_ x: @autoclosure () -> Int) -> Int {
        return x() + x()
    }
    print(twice(next()), k)
}
outer()

func first(_ xs: [Int], where test: (Int) throws -> Bool) rethrows -> Int {
    var i = 0
    while i < xs.count, try !test(xs[i]) {
        i += 1
    }
    for x in xs where try test(x) {
        return x + i * 100
    }
    return -1
}
print(first([1, 5, 9]) { $0 > 3 })
var left = 3
func take() throws -> Int? {
    left -= 1
    if left < -2 {
        throw Missing()
    }
    return left > 0 ? left : nil
}
while let x = try take() {
    print(x)
}
do {
    while try take() ?? 5 > 0 {
        print("left \(left)")
    }
} catch {
    print("stopped at \(left)")
}
