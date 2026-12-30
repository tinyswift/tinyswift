// Deinitializers that pass `self` around, all of whose references are gone
// when they end.
protocol Named {
    var name: String { get }
}

class Base: Named {
    let name: String
    var next: Base?
    init(_ name: String, _ next: Base? = nil) {
        self.name = name
        self.next = next
    }
    func me() -> Base {
        return self
    }
    func describe() -> String {
        let all: [Base] = [self, me(), self]
        return all.map { $0.name }.joined(separator: "+")
    }
    deinit {
        let same = me()
        let tell = { self.name + same.me().name }
        print("base", describe(), tell(), show(self), next?.name ?? "-")
    }
}

final class Derived: Base {
    var others: [Base] = []
    deinit {
        others = [me(), self]
        others.removeAll()
        var last: Base? = self
        while let l = last {
            last = l.next
        }
        print("derived", me().name, show(me()))
    }
}

func show(_ n: any Named) -> String {
    return "<\(n.name)>"
}

func pick(_ a: Base, _ b: Base) -> Base {
    return a.name < b.name ? a : b
}

final class Watched {
    weak var it: Base?
}

let w = Watched()

final class Shy {
    let name = "shy"
    deinit {
        let a = pick(Base("z"), Base("y"))
        print("shy", name, a.name, w.it == nil)
    }
}

func run() {
    let d = Derived("d", Base("n"))
    w.it = d
    print(w.it?.name ?? "gone")
    _ = pick(d, Base("e"))
}

run()
print(w.it == nil)
do {
    _ = Shy()
}
var list: Base?
for i in 0..<3 {
    list = Base("\(i)", list)
}
list = nil
print("done")
