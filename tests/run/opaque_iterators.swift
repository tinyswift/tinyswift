struct Fibonacci: Sequence { func makeIterator() -> some IteratorProtocol<Int> { var s = (0, 1); return AnyIterator { defer { s = (s.1, s.0 + s.1) }; return s.0 } } }
print(Fibonacci().prefix(8).map { $0 }, Array(Fibonacci().prefix { $0 < 10 }), Fibonacci().first { $0 > 50 }!, Fibonacci().prefix(while: { $0 < 5 }))
struct Words: Sequence { let t: String; func makeIterator() -> some IteratorProtocol<Substring> { t.split(separator: " ").makeIterator() } }
for w in Words(t: "a b c") { print(w) }
print(Words(t: "x yy").map { $0.count }, Array(Words(t: "q r")), Words(t: "q r").contains("r"))
struct Up: Sequence { func makeIterator() -> some IteratorProtocol<Int> { [1, 2, 3].makeIterator() } }
print(Up().reduce(0, +)); for x in Up() { print(x) }
