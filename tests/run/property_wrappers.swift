// Property wrappers: on properties, local variables and statics, with projected values.
@propertyWrapper
struct Clamped<T: Comparable> {
    private var value: T
    let low: T, high: T
    var wrappedValue: T {
        get { value }
        set { value = min(max(newValue, low), high) }
    }
    init(wrappedValue: T, _ low: T, _ high: T) {
        (self.low, self.high) = (low, high)
        value = min(max(wrappedValue, low), high)
    }
}
@propertyWrapper
struct Counted {
    var wrappedValue: Int { didSet { writes += 1 } }
    private(set) var writes = 0
    var projectedValue: Int { writes }
    init(wrappedValue: Int) { self.wrappedValue = wrappedValue }
}
@propertyWrapper struct Plain<Value> { var wrappedValue: Value }
@propertyWrapper final class Shared<Value> {
    var wrappedValue: Value
    var projectedValue: Shared<Value> { self }
    init(wrappedValue: Value) { self.wrappedValue = wrappedValue }
}
struct Player {
    @Clamped(0, 100) var health: Int = 120
    @Counted var score = 0
    @Plain var name: String
    @Plain var tags: [String] = []
    let id: Int
}
var p = Player(name: "Ann", id: 7)
print(p.health, p.score, p.name, p.tags, p.id)
p.health -= 150
p.score += 1
p.score = 5
p.name += "!"
p.tags.append("x")
print(p.health, p.score, p.$score, p.name, p.tags)
let q = Player(health: 50, score: 1, name: "Bo", tags: ["a"], id: 1)
print(q.health, q.$score, q.tags)
struct Later {
    @Plain var x: Int
    @Counted var y: Int
    init(x: Int, up: Bool) {
        self.x = x
        if up { y = 1 } else { y = 2 }
        y += 10
    }
}
let l = Later(x: 9, up: false)
print(l.x, l.y, l.$y)
final class Model {
    @Shared var text = "hi"
    @Plain private var secret: Int? = nil
    func set() { secret = 4; print(secret ?? 0) }
}
let m = Model()
let s = m.$text
m.text = "yo"
print(s.wrappedValue, m.text)
m.set()
func local() {
    @Clamped(0, 5) var n: Int = 9
    @Counted var k = 1
    n += 1
    k = 2
    k = 3
    print(n, k, $k)
    [1, 2].forEach { n -= $0 }
    print(n)
}
local()
enum Settings { @Plain static var level: Int = 3 }
Settings.level += 1
print(Settings.level)
