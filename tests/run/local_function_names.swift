// Local functions hide the variables around them that have their name.
func apply(_ f: (Int) -> Int, _ n: Int) -> Int {
    return f(n)
}

var count = "global"

func counter() -> (Int) -> Int {
    func count(_ n: Int) -> Int {
        return n < 1 ? 0 : 1 + apply(count, n - 1)
    }
    return count
}
print(counter()(3), count)

func generic<T: BinaryInteger>(_ x: T) -> Int {
    func count(_ n: T) -> Int {
        return n < 1 ? 0 : 1 + [n - 1].map(count)[0]
    }
    return count(x)
}
print(generic(4))

struct Shelf {
    var size = 2

    func sizes(_ all: [Int]) -> [Int] {
        func size(_ n: Int) -> Int {
            return n * self.size
        }
        return all.map(size)
    }
}
print(Shelf().sizes([1, 2]))

func nested() -> Int {
    let step = 10
    func inner() -> Int {
        func step(_ n: Int) -> Int {
            return n + 1
        }
        let twice: (Int) -> Int = { step(step($0)) }
        return twice(1) + [1].map(step)[0]
    }
    return inner() + step
}
print(nested())
