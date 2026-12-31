// Generic types whose methods give bigger instances of the same type.
struct Parser<Output> {
    let run: (inout Substring) -> Output?
    func map<T>(_ f: @escaping (Output) -> T) -> Parser<T> { .init { s in self.run(&s).map(f) } }
    func flatMap<T>(_ f: @escaping (Output) -> Parser<T>) -> Parser<T> {
            .init { s in
            let original = s
            guard let o = self.run(&s) else { return nil }
            guard let r = f(o).run(&s) else { s = original; return nil }
            return r
        }
    }
    func many(separatedBy sep: Parser<Void>) -> Parser<[Output]> {
            .init { s in
            var out: [Output] = []
            var rest = s
            while let x = self.run(&s) {
                rest = s
                out.append(x)
                if sep.run(&s) == nil { return out }
            }
            s = rest
            return out
        }
    }
}
let int = Parser<Int> { s in
    let digits = s.prefix(while: \.isNumber)
    guard let n = Int(digits) else { return nil }
    s.removeFirst(digits.count)
    return n
}
func literal(_ p: String) -> Parser<Void> {
    Parser { s in
        guard s.hasPrefix(p) else { return nil }
        s.removeFirst(p.count)
        return ()
    }
}
var input = "1,22,333;x"[...]
print(int.many(separatedBy: literal(",")).run(&input) ?? [], input)
struct Pile<T> {
    var all: [T]
    func pairs() -> Pile<(T, T)> { Pile<(T, T)>(all: zip(all, all.dropFirst()).map { ($0, $1) }) }
    func piles() -> Pile<[T]> { Pile<[T]>(all: [all, all]) }
    var maybe: Pile<T?> { Pile<T?>(all: all.map { $0 as T? } + [nil]) }
}
let pile = Pile(all: [1, 2, 3])
print(pile.pairs().all.count, pile.piles().piles().all, pile.maybe.all.count, pile.piles().maybe.all.count)
