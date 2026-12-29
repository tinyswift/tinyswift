// Computed global variables, and static properties with a setter.
var stored = 1
var twice: Int {
    get { stored * 2 }
    set { stored = newValue / 2 }
}
var greeting: String { "hello \(stored)" }
private var hidden: [Int] { return [stored, twice] }
print(twice, greeting, hidden)
twice = 10
print(stored, twice)
twice += 4
print(stored, greeting, hidden.count)

struct Settings {
    static var level = 3
    static var doubled: Int {
        get { level * 2 }
        set(value) { level = value / 2 }
    }
    static func raise() { doubled += 2 }
    var copy: Int { Settings.doubled }
}
Settings.doubled = 20
Settings.raise()
print(Settings.level, Settings().copy)

struct Box<T> {
    static var size: Int {
        get { stored }
        set { stored = newValue }
    }
}
Box<Int>.size = 4
print(Box<String>.size)
func change() {
    twice -= 2
    let twice = 5
    print(twice, stored)
}
change()
class Counter {
    static var names: [String] = []
    static func add(_ s: String) { last = s }
    static var last: String? {
        get { names.last }
        set { if let n = newValue { names.append(n) } else { names = [] } }
    }
}
Counter.last = "a"
Counter.last = "b"
print(Counter.names, Counter.last ?? "none")
Counter.last = nil
print(Counter.names.count)
