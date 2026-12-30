// Generic functions declared in functions and other blocks.
protocol Named { func name() -> String }
struct Dog: Named { func name() -> String { return "dog" } }
struct Cat: Named { func name() -> String { return "cat" } }

func pairs() {
    func swapped<A, B>(_ a: A, _ b: B) -> (B, A) {
        return (b, a)
    }
    print(swapped(1, "one"))
    print(swapped(true, 2.5).0)
    func describe(_ x: some Named) -> String {
        return "a \(x.name())"
    }
    print(describe(Dog()), describe(Cat()))
}
pairs()

// Two in different functions, before their declarations, recursive, and
// overloaded.
func first() -> String {
    return pick([3, 4]) + pick(["a", "b"])
    func pick<T>(_ xs: [T]) -> String { return "\(xs[0])" }
}
func last() -> String {
    func pick<T>(_ xs: [T]) -> String { return "\(xs[xs.count - 1])" }
    func pick<T>(_ x: T, times: Int) -> String {
        return times == 0 ? "" : "\(x)" + pick(x, times: times - 1)
    }
    return pick([3, 4]) + pick("z", times: 3) + "\(pick([true]))"
}
func pick<T>(_ xs: [T]) -> String { return "global" }
print(first(), last(), pick([1]))

struct Shelf {
    var items: [Int]
    let limit = 3
    func largest() -> Int? {
        func largest<C: Comparable>(of xs: [C]) -> C? {
            var best = xs.first
            for x in xs {
                if let b = best, b < x { best = x }
            }
            return best
        }
        return largest(of: items)
    }
    static func make() -> Shelf {
        @discardableResult
        func add<T: BinaryInteger>(_ x: T, to list: inout [Int]) -> Int {
            list.append(Int(x))
            return list.count
        }
        var list: [Int] = []
        add(UInt8(7), to: &list)
        add(9, to: &list)
        return Shelf(items: list)
    }
}
print(Shelf.make().largest() ?? 0)

// Its own names hide those around it.
func hides() {
    let x = "outer"
    func twice<T>(_ x: T) -> [T] {
        let all = [x, x]
        return all.map { x in x }
    }
    print(twice(4), x)
    let run = { (n: Int) -> Int in
        func same<T: Equatable>(_ a: T, _ b: T) -> Bool { a == b }
        return same(n, 4) ? 1 : same("a", "a") ? 2 : 3
    }
    print(run(4), run(5))
}
hides()
if pick([0]) == "global" {
    func boxed<T>(_ x: T) throws -> [T?] { return [x, nil] }
    print((try? boxed(1)) ?? [])
}
