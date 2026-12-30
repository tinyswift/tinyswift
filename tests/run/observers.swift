// Observers of global and local variables, and of static and inherited
// properties.
var level = 1 {
    willSet { print("level will be \(newValue)") }
    didSet {
        print("level was \(oldValue), is \(level)")
        if level > 10 { level = 10 }
    }
}
level = 5
level += 20
print(level)

var names: [String] = [] { didSet { print(oldValue.count, "->", names.count) } }
names.append("a")
names += ["b", "c"]
names[0] = "z"
print(names)

func change(_ n: inout Int) { n *= 2 }
change(&level)

struct Settings {
    static var volume = 3 {
        didSet {
            guard volume != oldValue else { return }
            print("volume \(oldValue) -> \(volume)")
        }
    }
    static var log: [String] = ["start"] { willSet(new) { print("log grows to \(new.count)") } }
    static func louder() { volume += 1 }
}
Settings.volume = 3
Settings.louder()
Settings.volume *= 2
Settings.log.append("end")
print(Settings.volume, Settings.log)

enum Mode { static var current: Int? = nil { didSet { print(oldValue ?? 0, self.current ?? 0) } } }
Mode.current = 4

func local() -> Int {
    var changes = 0
    var total: Int = 0 {
        willSet { if newValue < 0 { return }; changes += 1 }
        didSet { if total < 0 { total = oldValue } }
    }
    for i in 1...3 { total += i }
    total -= 100
    let add = { total += 10 }
    add()
    print(total)
    return changes
}
print(local())

class View {
    var width = 1 { didSet { print("View.width", oldValue, width) } }
    var title = "none"
    func grow() { width += 1 }
}
class Label: View {
    override var width: Int {
        willSet { print("Label.width will be", newValue) }
        didSet { if width > 5 { self.width = 5; return }; print("Label.width", oldValue, width) }
    }
    override var title: String { didSet { print("title \(oldValue) \(title)") } }
}
let label = Label()
label.width = 9
label.grow()
label.title = "x"
(label as View).title += "y"

func title(volume: Int) -> Int { volume }
var volume = 1 { didSet { print(title(volume: volume), [volume, 2].count, volume > 1 ? volume : 0) } }
volume = 7

// A closure in an observer uses the property like any other code.
var count = 0 {
    didSet {
        let more = { if count < 3 { count += 1 } }
        more()
        print("count", oldValue, count)
    }
}
count = 1

// `super` in a closure, and its properties set.
class A { var w: Int { 3 }; func f() -> Int { 4 } }
class B: A { override var w: Int { let g = { super.w + 1 }; return g() }
    override func f() -> Int { let g = { super.f() + 1 }; return g() } }
print(B().w, B().f())

class Base { var s = 1; var w: Int { get { s } set { s = newValue } } }
class Derived: Base { override var w: Int { get { super.w } set { super.w = newValue; print("Derived") } } }
let derived = Derived()
derived.w = 9
print(derived.w)

class Plain { var v = 1; var w: Int { get { v } set { ({ () -> Void in if self.v > 0 { self.v = newValue } })() } } }
class Closed: Plain { override var w: Int { get { 1 } set { ({ () -> Void in if w > 0 { self.v = newValue } })() } } }
let closed = Closed(); closed.w = 4; print(closed.v)
