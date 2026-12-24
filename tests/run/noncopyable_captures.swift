// Closures passed to non-escaping parameters may borrow noncopyable
// variables, and mutate them in place.

struct Meter: ~Copyable {
    var reading: Int
    deinit { print("meter \(reading) retired") }
    borrowing func show() -> String { "meter at \(reading)" }
    mutating func advance() { reading += 1 }
}

func repeatTimes(_ n: Int, _ body: () -> Void) {
    for _ in 0..<n {
        body()
    }
}

func sum(_ xs: [Int], _ weight: (Int) -> Int) -> Int {
    var total = 0
    for x in xs {
        total += weight(x)
    }
    return total
}

func retire(_ m: consuming Meter) {
    print("retiring")
}

func demo() {
    var m = Meter(reading: 7)
    repeatTimes(2) {
        print(m.show())
    }
    let s = sum([1, 2, 3]) { x in x * m.reading }
    print("weighted sum:", s)
    repeatTimes(3) {
        m.advance()
    }
    print(m.show())
    retire(m)
}

demo()
