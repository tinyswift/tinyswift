// Ranges of types that are `Strideable` in whole steps.

struct Day: Strideable, Hashable, CustomStringConvertible {
    var number: Int
    func distance(to other: Day) -> Int { other.number - number }
    func advanced(by n: Int) -> Day { Day(number: number + n) }
    var description: String { "day \(number)" }
}

enum Level: Int, Strideable {
    case low, middle, high
    func distance(to other: Level) -> Int { other.rawValue - rawValue }
    func advanced(by n: Int) -> Level { Level(rawValue: rawValue + n)! }
}

let first = Day(number: 1)
let last = Day(number: 4)
for day in first...last { print(day) }
for day in first..<last where day.number % 2 == 1 { print("odd", day) }
for _ in first..<first { print("never") }

let week = first..<Day(number: 8)
print(week.count, week.first!, week.last!, week.isEmpty, week.contains(last))
print(week.map { $0.number * 10 })
print(week.filter { $0.number > 5 }, Array(first...last))
print(week.reversed().first!, week.prefix(2), week.dropFirst(5), week.suffix(1))
print(week.reduce(0) { $0 + $1.number }, week[last], week.index(after: first))
for (i, day) in (first...last).enumerated() where i > 1 { print(i, day) }
for level in Level.low...Level.high { print(level) }
print((Level.low..<Level.high).count)

func total<S: Sequence>(_ days: S) -> Int where S.Element == Day {
    var sum = 0
    for day in days { sum += day.number }
    return sum
}
print(total(first...last), total(stride(from: first, to: last, by: 2)))
