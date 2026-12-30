// Functions and methods that differ in the types of their generic
// parameters, or in their results.
protocol P1 {}
protocol P2: P1 {}
protocol Shape { associatedtype Side; var side: Side { get } }
struct A: P1 {}
struct B: P2 {}
struct Sq: Shape { var side: Int { return 2 } }
struct Tx: Shape { var side: String { return "s" } }

func f0<T: P1>(_ t: T) -> String { return "P1" }
func f0<T: P2>(_ t: T) -> String { return "P2" }
func f0<T>(_ t: T) -> String { return "any" }
print(f0(A()), f0(B()), f0(3))

func g<T>(_ t: T) -> String { return "T" }
func g<T>(_ t: [T]) -> String { return "[T]" }
func g<T>(_ t: T?) -> String { return "T?" }
func g<K, V>(_ t: [K: V]) -> String { return "[K: V]" }
func g(_ t: Double) -> String { return "Double" }
let some: Int? = 1
print(g(1), g([1]), g(some), g(["a": 1]), g(1.5), g("x"))

func h<S: Shape>(_ s: S) -> String { return "shape" }
func h<S: Shape>(_ s: S) -> String where S.Side: Comparable { return "sorted" }
func h<S: Shape>(_ s: S) -> String where S.Side == String { return "text" }
print(h(Sq()), h(Tx()))

func two<T: P1, U: P1>(_ t: T, _ u: U) -> Int { return 2 }
func two<T: P1>(_ t: T, _ u: T) -> Int { return 1 }
print(two(A(), B()), two(A(), A()))

func make() -> Int { return 7 }
func make() -> String { return "seven" }
func make<T: P1>(_ t: T) -> Int { return 8 }
func make<T: P1>(_ t: T) -> String { return "eight" }
let i: Int = make(), s: String = make()
print(i, s)
let j: Int = make(A()), k: String = make(A())
print(j, k)

struct Box<E> {
    var e: E
    func with<T>(_ t: T) -> String { return "with T" }
    func with<T>(_ t: [T]) -> String { return "with [T]" }
    func with(_ t: Int) -> String { return "with Int" }
    func get() -> E { return e }
    func get() -> [E] { return [e, e] }
    init(_ e: E) { self.e = e }
    init<S: Sequence>(_ s: S, _ first: E) where S.Element == E { e = first }
    init<S: Shape>(_ s: S, _ first: E) { e = first }
    static func of<T: P1>(_ t: T) -> Int { return 1 }
    static func of<T: Shape>(_ t: T) -> Int { return 2 }
}
let b = Box(4)
print(b.with(1), b.with("a"), b.with([1]), (b.get() as Int) + 1, (b.get() as [Int]).count)
print(Box([1, 2], 3).e, Box(Sq(), 5).e, Box<Int>.of(A()), Box<Int>.of(Sq()))

extension P1 {
    func rank<T: P1>(_ t: T) -> Int { return 1 }
    func rank<T: Shape>(_ t: T) -> Int { return 2 }
    func both(_ t: Int) -> String { return f0(self) }
}
print(A().rank(B()), A().rank(Tx()), B().both(1))
func inner<T: P2>(_ t: T) -> String { return f0(t) + f0([t]) }
print(inner(B()))
