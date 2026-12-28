// Protocols that only classes conform to, and `T: AnyObject`.
protocol Counting: AnyObject {
    var count: Int { get set }
    func reset()
}

final class Clicks: Counting {
    var count = 0

    func reset() {
        count = 0
    }
}

func bump<T: Counting>(_ c: T, by n: Int) {
    c.count += n
}

func isSame<T: AnyObject>(_ a: T, _ b: T) -> Bool {
    return a === b
}

final class Holder<T: AnyObject> {
    let held: T

    init(_ held: T) {
        self.held = held
    }
}

func describe(_ c: any Counting) -> String {
    c.reset()
    return "count \(c.count)"
}

let clicks = Clicks()
bump(clicks, by: 3)
bump(clicks, by: 4)
print(clicks.count, isSame(clicks, clicks), isSame(clicks, Clicks()))
print(isSame(Holder(clicks).held, clicks))
print(describe(clicks), clicks.count)
