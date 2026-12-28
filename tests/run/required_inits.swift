// `required` initializers, and initializers that call the superclass's
// `init()` by themselves.
protocol Made {
    init(size: Int)
    var size: Int { get }
}

class Shape: Made {
    let size: Int

    required init(size: Int) {
        self.size = size
    }

    func describe() -> String {
        return "shape \(size)"
    }
}

class Square: Shape {
    let side: Int

    required init(size: Int) {
        side = size * 2
        super.init(size: size)
    }

    override func describe() -> String {
        return "square \(size) \(side)"
    }
}

final class Plain: Shape {
    var extra = 7
}

func make<T: Made>(_ n: Int, like: T) -> T {
    return T(size: n)
}

func converted<T: BinaryInteger>(_ xs: [Int], like _: T) -> T {
    var total = T.zero
    for x in xs {
        total += T(x)
    }
    return total
}

struct Point: Made {
    let size: Int
}

print(make(5, like: Square(size: 1)).describe(), make(6, like: Point(size: 0)).size)
print(converted([250, 5], like: UInt8(0)))
print(Shape(size: 1).describe(), Square(size: 2).describe(), Plain(size: 3).describe(), Plain(size: 3).extra)

struct Refused: Error {
    let why: String
}

var allowed = true

class Resource {
    var log: [String] = []

    init() throws {
        if !allowed {
            throw Refused(why: "closed")
        }
        log.append("resource")
    }
}

final class File: Resource {
    let name: String

    init(name: String) throws {
        self.name = name
    }
}

for open in [true, false] {
    allowed = open
    do {
        let f = try File(name: "a.txt")
        print(f.name, f.log)
    } catch let e as Refused {
        print("refused:", e.why)
    } catch {
        print("other")
    }
}

class Counter {
    var n = 1

    init() {}

    init(from n: Int) {
        self.n = n
    }
}

final class Twice: Counter {
    var twice: Int

    init(_ n: Int) {
        twice = n * 2
        super.init()
    }

    init(both n: Int) {
        twice = n
        super.init(from: n)
    }
}

print(Twice(4).n, Twice(4).twice, Twice(both: 5).n)

class Sums {
    let total: Int

    init(_ xs: Int..., scale: Int = 1) {
        var sum = 0
        for x in xs {
            sum += x
        }
        total = sum * scale
    }

    init(named name: String, _ xs: Int...) {
        total = name.count + xs.count
    }
}

final class MoreSums: Sums {}

print(MoreSums(1, 2, 3).total, MoreSums(1, 2, scale: 5).total, MoreSums(named: "ab", 7, 8).total)

// An extension of a protocol gives its initializers to classes, too.
protocol Sized {
    init(width: Int)
}

extension Sized {
    init(width: Int) {
        fatalError("no width")
    }
}

class Box: Sized {
    let n: Int

    init(n: Int) {
        self.n = n
    }
}

final class Crate: Box {}

print(Box(n: 3).n, Crate(n: 4).n)
