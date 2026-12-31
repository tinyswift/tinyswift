// Types of a program that conform to `Strideable`.
struct Day: Strideable, CustomStringConvertible {
    var number: Int
    var description: String { "day \(number)" }
    func distance(to other: Day) -> Int { other.number - number }
    func advanced(by n: Int) -> Day { Day(number: number + n) }
}

struct Meters: Strideable, Hashable {
    var value: Double
    func distance(to other: Meters) -> Double { other.value - value }
    func advanced(by n: Double) -> Meters { Meters(value: value + n) }
}

let monday = Day(number: 1)
for day in stride(from: monday, to: Day(number: 8), by: 3) {
    print(day)
}
print(stride(from: Day(number: 9), through: monday, by: -4).map { $0.number })
print(monday < monday.advanced(by: 1), monday == Day(number: 1), monday > Day(number: 0))
print(max(monday, Day(number: 4)))
for m in stride(from: Meters(value: 0), through: Meters(value: 1), by: 0.5) {
    print(m.value)
}
print(stride(from: Meters(value: 0), to: Meters(value: 1), by: -0.5).map { $0.value }.count)

// Generic code, with the library's numbers too.
func steps<T: Strideable>(_ a: T, _ b: T, by s: T.Stride) -> Int {
    var n = 0
    for _ in stride(from: a, through: b, by: s) {
        n += 1
    }
    return n
}
print(steps(1, 10, by: 3), steps(0.0, 1.0, by: 0.25), steps(monday, Day(number: 5), by: 2))

func middle<T: Strideable>(_ a: T, _ b: T) -> T where T.Stride == Int {
    return a.advanced(by: a.distance(to: b) / 2)
}
print(middle(10, 20), middle(monday, Day(number: 9)), middle(UInt8(3), 9))

extension Strideable {
    func next(_ n: Stride) -> Self {
        return advanced(by: n)
    }
}
print(monday.next(6), 5.next(2))

let days = monday...Day(number: 5)
print(days.contains(Day(number: 3)), days.contains(Day(number: 6)), days.upperBound)
