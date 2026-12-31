// `a > b` and `a <= b`, which are made of `<`, evaluate `a` first.
struct V: Comparable {
    var n: Int
    static func < (a: V, b: V) -> Bool { a.n < b.n }
}
func v(_ n: Int) -> V {
    print("v\(n)", terminator: " ")
    return V(n: n)
}
print(v(1) < v(2))
print(v(1) > v(2))
print(v(1) <= v(2))
print(v(1) >= v(2))
func compare<T: Comparable>(_ a: () -> T, _ b: () -> T) {
    print(a() > b(), a() <= b(), a() >= b())
}
compare({ v(3) }, { v(4) })
var last = V(n: 1)
func next() -> V {
    last.n += 1
    return last
}
print(last > next(), last <= next(), next() > last)
print(ContinuousClock.now <= ContinuousClock.now, SuspendingClock.now > SuspendingClock.now)
let start = ContinuousClock.now
let d = Duration.seconds(1.5) + .milliseconds(2.5)
print(d, d * 2, d / 2, d / Duration.seconds(1))
print(start.duration(to: .now) < .seconds(5), start + .seconds(2) > start)
