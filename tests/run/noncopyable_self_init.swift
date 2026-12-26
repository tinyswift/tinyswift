// Initializers of noncopyable types that assign `self` or call another
// initializer: the object they started with is not a value, so it has no end.
struct File: ~Copyable {
    var id: Int
    var name: String
    var mode = "r"
    init(id: Int, name: String) {
        self.id = id
        self.name = name
    }
    init(copyOf other: borrowing File) {
        self.init(id: other.id + 100, name: other.name + " copy")
    }
    init(writing id: Int) {
        self.init(id: id, name: "file \(id)")
        mode = "w"
    }
    init(_ ids: [Int]) {
        switch ids.count {
        case 0: self.init(id: 0, name: "none")
        case 1: self = File(id: ids[0], name: "one")
        default: self.init(id: ids.count, name: "many")
        }
    }
    mutating func reopen() {
        self = File(id: id + 1, name: name)
    }
    deinit { print("close", id, name, mode) }
}
struct Temp: ~Copyable {
    var degrees: Int
    var unit: String
    init(degrees: Int, unit: String) {
        self.degrees = degrees
        self.unit = unit
    }
    init(warmerThan t: borrowing Temp) {
        self = Temp(degrees: t.degrees + 1, unit: t.unit)
    }
    init(_ hot: Bool) {
        if hot {
            self = Temp(degrees: 40, unit: "C")
        } else {
            self = Temp(degrees: 0, unit: "F")
        }
        degrees += 2
    }
    deinit { print("end", degrees, unit) }
}
struct Pair: ~Copyable {
    var a: File
    var b: File
    init(a: consuming File, b: consuming File) {
        self.a = a
        self.b = b
    }
    init(_ n: Int) {
        self.init(a: File(id: n, name: "a"), b: File(id: n + 1, name: "b"))
    }
}
enum Slot: ~Copyable {
    case empty
    case held(File)
    init(_ n: Int) {
        if n > 0 {
            self = .held(File(id: n, name: "slot"))
        } else {
            self = .empty
        }
    }
    borrowing func show() {
        switch self {
        case .empty: print("empty")
        case .held(let f): print("held", f.id)
        }
    }
}
func files() {
    var a = File(id: 1, name: "log")
    let b = File(copyOf: a)
    print(a.id, b.id, b.name)
    a.reopen()
    print("reopened", a.id)
}
func writing() {
    let f = File(writing: 5)
    print("open", f.id, f.mode)
}
func many() {
    let lists: [[Int]] = [[], [7], [1, 2, 3]]
    for ids in lists {
        let f = File(ids)
        print(f.id, f.name)
    }
}
func temps() {
    let a = Temp(true)
    let b = Temp(warmerThan: a)
    print(a.degrees, b.degrees)
    let c = Temp(false)
    print(c.degrees)
}
func next(_ s: String) -> Int {
    print("next", s)
    return 5
}
struct Copied {
    var x = next("copied")
    var y: Int
    init(y: Int) { self.y = y }
    init() { self.init(y: 1) }
}
struct Moved: ~Copyable {
    var x = next("moved")
    var y: Int
    init(y: Int) { self.y = y }
    init() { self.init(y: 2) }
}
func defaults() {
    let a = Copied()
    let b = Moved()
    print(a.x + a.y, b.x + b.y)
}
func pair() {
    let p = Pair(20)
    print(p.a.id + p.b.id)
}
func slot(_ n: Int) {
    let s = Slot(n)
    s.show()
}
files()
writing()
many()
temps()
defaults()
pair()
slot(3)
slot(0)
