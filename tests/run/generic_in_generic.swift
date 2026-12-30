// Generic types in generic types.
struct Outer<A> {
    enum Kind { case a, b }
    struct Inner<B> {
        var a: A
        var b: B
        var kind = Kind.b
        func flip() -> Outer<B>.Inner<A> { return Outer<B>.Inner(a: b, b: a) }
        func same() -> Inner<B> { return self }
        func other<C>(_ c: C) -> Inner<C> { return Inner<C>(a: a, b: c) }
    }
    var items: [Inner<Int>] = []
    mutating func add(_ a: A) { items.append(Inner(a: a, b: items.count)) }
    func made<C>(_ a: A, _ c: C) -> Inner<C> { return Inner<C>(a: a, b: c) }
}
var o = Outer<String>()
o.add("x"); o.add("y")
print(o.items[1].b, o.items[1].a, o.items[0].kind)
let i = Outer<Int>.Inner<Bool>(a: 1, b: true)
print(i.flip().a, i.same().b, i.other("c").b, i)
print(type(of: i), o.made("q", 2.5).b)
