// Variables with a property wrapper and observers.

@propertyWrapper
struct Clamped {
    private var value: Int
    let range: ClosedRange<Int>
    var projectedValue: Bool { value == range.upperBound }

    init(wrappedValue: Int, _ range: ClosedRange<Int>) {
        self.range = range
        value = min(max(wrappedValue, range.lowerBound), range.upperBound)
    }

    var wrappedValue: Int {
        get { value }
        set { value = min(max(newValue, range.lowerBound), range.upperBound) }
    }
}

@propertyWrapper
final class Shared<T> {
    var wrappedValue: T
    init(wrappedValue: T) { self.wrappedValue = wrappedValue }
}

class Player {
    var log: [String] = []
    @Clamped(0...100) var health = 150 {
        willSet { log.append("will \(newValue)") }
        didSet {
            if oldValue == health { return }
            log.append("\(oldValue) to \(health), full: \($health)")
        }
    }

    init(health: Int) {
        // (No observer here.)
        self.health = health
        self.health += 1
    }
}

let player = Player(health: 50)
print(player.health, player.log)
player.health += 30
player.health = 400
player.health = 300
print(player.health, player.$health)
player.log.forEach { print($0) }

struct Settings {
    @Clamped(1...5) var level: Int = 3 {
        didSet(before) { changes += level - before }
    }
    @Shared var name: String = "none" {
        willSet(next) { print("name: \(name), then \(next)") }
    }
    @Shared @Clamped(0...9) var digit = 4 {
        didSet { print("digit: \(oldValue), then \(digit)") }
    }
    var changes = 0
}

var settings = Settings()
settings.level = 9
settings.level -= 1
settings.name = "some"
settings.digit = 2
print(settings.level, settings.changes, settings.name, settings.digit)
settings.digit = 12
print(settings.digit)
var other = Settings(level: 0, name: "other")
other.name += "!"
print(other.level, other.changes, other.name)

func local() {
    var seen = 0
    @Clamped(0...10) var n = 5 {
        didSet { seen += n }
    }
    n = 20
    n = -3
    n += 2
    print(n, seen)
}
local()
