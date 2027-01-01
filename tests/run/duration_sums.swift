// Arithmetic with durations, and branches that keep the old value.

var total = Duration.zero
total += .seconds(2)
total += .milliseconds(500)
total -= .milliseconds(100)
print(total, total == .milliseconds(2400))
total *= 2
print(total)
total /= 4
print(total, total / .milliseconds(100))
total = total * 0.5
print(total)
print(Duration(secondsComponent: 3, attosecondsComponent: 250_000_000_000_000_000))

let steps = [("a", Duration.milliseconds(20)), ("b", .seconds(1))]
let sum = steps.reduce(into: (time: Duration.zero, names: "")) {
    $0.time += $1.1
    $0.names += $1.0
}
print(sum.time, sum.names)

struct Machine {
    enum State: Equatable { case idle, busy(Int) }
    var state = State.idle
    var count = 0

    mutating func step(_ go: Bool) {
        state =
            switch state {
        case .idle where go: .busy(1)
        case .busy(let n) where n < 2: .busy(n + 1)
        case .busy: .idle
        default: state
        }
        count = if go { count + 1 } else { count }
    }
}
var machine = Machine()
for go in [false, true, false, false] {
    machine.step(go)
    print(machine.state == .idle, machine.count)
}
var level = 3
level = if level > 5 { 5 } else { level }
print(level)

// The place is found once.
var calls = 0
func next() -> Int {
    calls += 1
    return calls
}
var laps = [Duration.zero, .zero, .zero]
laps[next()] += .seconds(1)
laps[next()] += .seconds(2)
laps[0] -= .milliseconds(1)
print(laps.map { $0 / .seconds(1) }, calls)
var spent: [String: Duration] = [:]
for (name, time) in steps + steps {
    spent[name, default: .zero] += time
}
print(spent["a"]!, spent["b"]!)

final class Stopwatch {
    var total = Duration.zero { didSet { changes += 1 } }
    var changes = 0
    var limit: Duration? = .seconds(1)
}
let watch = Stopwatch()
watch.total += .seconds(1)
watch.total += .seconds(1)
watch.limit! *= 3
watch.limit? += .seconds(1)
print(watch.total, watch.changes, watch.limit!)
