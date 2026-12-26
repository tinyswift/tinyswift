// Arguments taken from what the called method, or an inout parameter,
// changes: the call has its own copy.
struct Record {
    var names: [String]
    var note: String?
}

struct Walker {
    var last: Record? = Record(names: ["a", "b"], note: "first")
    var words = ["one", "two", "three"]
    var log: [String] = []

    mutating func visit(_ r: Record?, _ depth: Int) {
        guard let r = r else {
            return
        }
        for k in 0..<r.names.count {
            last = Record(names: [], note: nil)
            words = []
            log.append("\(depth): \(r.names[k]) \(r.note ?? "-")")
        }
    }

    mutating func addAll(_ items: [String]) {
        for w in items {
            words.removeAll()
            log.append(w)
        }
        log.append("\(items.count) left")
    }

    mutating func start() {
        addAll(words)
        visit(last, 1)
        visit(last, 2)
    }
}

func fill(_ items: inout [String], from other: [String]) {
    items = []
    for x in other {
        items.append(x + "!")
    }
}

var w = Walker()
w.start()
print(w.log, w.words.count)
var list = ["x", "y"]
fill(&list, from: list)
print(list)
w.words = ["p", "q"]
w.addAll(w.words)
print(w.log.count, w.words)
