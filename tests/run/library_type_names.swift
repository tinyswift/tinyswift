// Types with names the library's types have too: the program's win in its
// own code, and the library keeps using its own.
struct Duration {
    var minutes: Int
    var text: String {
        return "\(minutes) min"
    }
    static func + (a: Duration, b: Duration) -> Duration {
        return Duration(minutes: a.minutes + b.minutes)
    }
}

extension Duration: Equatable {
    struct Unit {
        var name = "minute"
    }
}

enum Result {
    case won(by: Int)
    case lost
}

final class Mutex {
    var locked = false
    func lock() {
        locked = true
    }
}

protocol Clock {
    func read() -> Duration
}

struct Kitchen: Clock {
    let left: Duration
    func read() -> Duration {
        return left
    }
}

func longest(_ all: [Duration]) -> Duration? {
    var best: Duration? = nil
    for d in all where d.minutes > (best?.minutes ?? 0) {
        best = d
    }
    return best
}

let tea = Duration(minutes: 5)
print(tea.text, tea)
print(tea + tea == Duration(minutes: 10), Duration.Unit().name)
print(longest([tea, Duration(minutes: 7), tea])!)
let clocks: [any Clock] = [Kitchen(left: tea)]
print(clocks[0].read())
for r in [Result.won(by: 2), Result.lost] {
    switch r {
    case .won(let n):
        print("won by \(n)")
    case .lost:
        print("lost")
    }
}
let m = Mutex()
m.lock()
print(m.locked)

// The library's own `Duration` and clocks are behind these.
let clock = ContinuousClock()
let start = clock.now
print(clock.now - start >= .zero)
