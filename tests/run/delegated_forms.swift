// Initializers that call failable and throwing ones with `try?` and `!`,
// tuples made through a type alias, variables declared together and given
// values later, and assignments in `? :`.

enum Failure: Error { case negative }

class Base {
    var x: Int

    init?(_ n: Int) {
        if n < 0 { return nil }
        x = n
    }

    init(checked n: Int) throws {
        if n < 0 { throw Failure.negative }
        x = n
    }

    convenience init?(maybe n: Int) {
        try? self.init(checked: n)
        x += 100
    }

    convenience init(sure n: Int) {
        try! self.init(checked: n)
    }

    convenience init(force n: Int) {
        self.init(n)!
        x *= 2
    }
}

final class Derived: Base {
    let name: String

    init?(name: String, _ n: Int) {
        self.name = name
        try? super.init(checked: n)
    }
}

struct Positive {
    var value: Int

    init?(_ n: Int) {
        guard n > 0 else { return nil }
        value = n
    }

    init(checked n: Int) throws {
        if n <= 0 { throw Failure.negative }
        value = n
    }

    init(force n: Int) { self.init(n)! }

    init?(maybe n: Int) { try? self.init(checked: n) }
}

func initializers() {
    for n in [1, -1] {
        print(Base(maybe: n)?.x ?? -1)
        print(Derived(name: "d", n)?.name ?? "none")
        print(Positive(maybe: n)?.value ?? -100)
    }
    print(Base(sure: 2).x)
    print(Base(force: 3).x)
    print(Positive(force: 4).value)
}
initializers()

typealias Point = (x: Int, y: Int)
typealias Answer = (code: Int, text: String?)

func moved(_ p: Point) -> Point { Point(x: p.x + 1, y: p.y + 1) }
print(moved((1, 2)))
let answer = Answer(code: 200, text: nil)
print(answer.code, answer.text ?? "no text")

func split(_ n: Int) -> String {
    let (size, word): (Int, String)
    var (low, high): (Int, Int)
    if n > 10 {
        (size, word) = (n, "big")
        (low, high) = (11, 99)
    } else {
        size = 0
        word = "small"
        low = 0
        high = 10
    }
    low += size
    high -= 1
    return "\(size) \(word) \(low)...\(high)"
}
print(split(3), split(30))

func marks(_ words: [String]) -> String {
    var out = ""
    var count = 0
    for w in words {
        out.isEmpty ? out += w : out.append(", " + w)
        w.count > 2 ? count += 1 : ()
    }
    return "\(out) (\(count))"
}
print(marks(["one", "to", "three"]))
