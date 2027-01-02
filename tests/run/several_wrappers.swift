// Several property wrappers on one variable: the first is the outermost.

@propertyWrapper
struct Clamped {
    private var value: Int
    private let range: ClosedRange<Int>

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
struct Logged<Value> {
    private var value: Value
    private var log: [String] = []

    init(wrappedValue: Value) {
        value = wrappedValue
    }

    var wrappedValue: Value {
        get { value }
        set {
            log.append("set")
            value = newValue
        }
    }

    var projectedValue: [String] { log }
}

@propertyWrapper
struct Labelled<Value> {
    var wrappedValue: Value
    let label: String

    init(wrappedValue: Value, label: String = "none") {
        self.wrappedValue = wrappedValue
        self.label = label
    }

    var projectedValue: String { label }
}

@propertyWrapper
final class Shared<Value> {
    var wrappedValue: Value

    init(wrappedValue: Value) {
        self.wrappedValue = wrappedValue
    }
}

@propertyWrapper
struct Keyed {
    var wrappedValue: Labelled<Int>

    init(wrappedValue: Labelled<Int> = Labelled(wrappedValue: 7), key: String) {
        self.wrappedValue = wrappedValue
    }
}

struct Player {
    @Logged @Clamped(0...10) var level = 50
    @Labelled(label: "name") @Logged var name = "bob"
    @Labelled @Labelled(label: "inner") @Logged var tags: [String] = []
    @Logged @Labelled(label: "score") var score: Int
    @Keyed(key: "seven") @Labelled var luck: Int
}

var p = Player(name: "ann", score: 0)
print(p.level, p.name, p.tags, p.score, p.luck, p.$level, p.$name, p.$tags)
p.level = -3
p.level += 4
p.name += "a"
p.tags.append("new")
p.score = 7
p.luck += 1
print(p.level, p.name, p.tags, p.score, p.luck, p.$level, p.$score)

final class Model {
    @Shared @Labelled(label: "count") var count: Int
    @Logged @Clamped(1...3) var size: Int = 1

    init(count: Int, size: Int) {
        self.count = count
        self.size = size
        self.size = size + 1
    }
}

let m = Model(count: 2, size: 1)
m.count += 1
print(m.count, m.size, m.$size)

func local() {
    @Logged @Clamped(0...5) var x = 9
    x -= 1
    print(x, $x)
}

local()
