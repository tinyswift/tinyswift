// A value is what it was when its turn came, whatever later parts of the
// expression do to the variable it is from.
struct Deck {
    var cards = [1, 2, 3]

    mutating func draw() -> Int {
        return cards.removeLast()
    }

    func total(plus x: Int) -> Int {
        return cards.reduce(0, +) + x
    }
}

final class Table {
    var deck = Deck()
    var log = "log" + String(1)

    func note(_ x: Int) -> String {
        log += "," + String(x)
        return "noted"
    }
}

func shout(_ s: inout String) -> String {
    s = s + "!" + String(s.utf8.count)
    return "<" + s + ">"
}

func cut(_ xs: inout [Int]) -> [Int] {
    let x = xs.removeLast()
    xs.append(x * 10)
    xs.append(1)
    return [x]
}

var global = "g" + String(1)

func setGlobal(_ x: Int) -> String {
    global = "new" + String(x) + "abc"
    return "r"
}

func check() {
    var xs = [1, 2, 3]
    print(xs, xs.removeLast(), xs)
    print("\(xs) \(xs.removeLast()) \(xs)")
    xs = [1, 2, 3]
    print(xs + cut(&xs), xs)
    print(xs == cut(&xs), xs)
    print((xs, cut(&xs), xs))
    print([xs, cut(&xs), xs])
    print(xs.contains(cut(&xs)[0]), xs[0], cut(&xs), xs[0])
    print(xs.map { $0 + 1 }, cut(&xs), xs)

    var s = "a" + String(xs.count)
    print(s + shout(&s))
    print(s, shout(&s), s)
    print("\(s) \(shout(&s)) \(s)")
    print([s, shout(&s), s])
    print(s.isEmpty ? s : s + shout(&s), s)

    print(global + setGlobal(1) + global)
    print(global, setGlobal(2), global)

    var o: [Int]? = [1, 2]
    print(o ?? [], o!.removeLast(), o ?? [])
    print(o! + [o!.removeLast()], o!)

    var d = Deck()
    print(d.cards, d.draw(), d)
    print(d.total(plus: d.draw()), d.cards)
    var pair = ([1, 2, 3], "x")
    print(pair, pair.0.removeLast(), pair.0)

    let t = Table()
    print(t.deck.cards, t.deck.draw(), t.deck.cards)
    print(t.log, t.note(1), t.log + t.note(2) + t.log)

    var groups = [1: [1]]
    print(groups, groups.removeValue(forKey: 1)!, groups)
}

check()

// Storage that an assignment changes stays in place while its index is
// worked out.
struct Cell: Hashable {
    var x: Int
}
var visits: [Cell: Int] = [:]
visits[Cell(x: 1), default: 0] += 1
visits[Cell(x: 1), default: 0] += 1
visits[Cell(x: 2)] = 7
var rows = [[1, 2], [3, 4]]
func one() -> Int {
    return 1
}
rows[one()][one()] += 5
rows[one()].append(one())
rows[one() - 1][0..<one()] = [8, 9]
print(visits[Cell(x: 1)]!, visits[Cell(x: 2)]!, visits.count, rows)
