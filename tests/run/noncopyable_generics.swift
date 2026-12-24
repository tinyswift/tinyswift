// Noncopyable generics: T: ~Copyable parameters and generic noncopyable
// structs, instantiated with noncopyable and copyable types.
struct Token: ~Copyable {
    let id: Int
    deinit { print("drop", id) }
}
struct Box<T: ~Copyable>: ~Copyable {
    var value: T
    var label: String
    init(_ v: consuming T, label: String) {
        value = v
        self.label = label
    }
    func read(_ f: (borrowing T) -> Int) -> Int {
        return f(value)
    }
}
func take<T: ~Copyable>(_ x: consuming T) {
    print("consumed")
}
func inspect<T: ~Copyable>(_ x: borrowing T, _ f: (borrowing T) -> Int) -> Int {
    return f(x)
}
func demo() {
    let t = Token(id: 1)
    print(inspect(t) { $0.id })
    take(t)
    take(5)
    let b = Box(Token(id: 7), label: "seven")
    print(b.label, b.read { $0.id * 2 })
    let n = Box(42, label: "int")
    print(n.label, n.read { $0 + 1 })
    take(b)
    print("end")
}
demo()
