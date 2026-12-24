// Throwing class initializers, also through super.init: a failing one
// frees the new object.
struct BadInput: Error {}
class Shape {
    var name: String
    var tags: [String]
    init(name: String) throws {
        tags = ["shape"]
        if name.isEmpty { throw BadInput() }
        self.name = name
    }
}
final class Square: Shape {
    var side: Int
    init(side: Int) throws {
        if side < 0 { throw BadInput() }
        self.side = side
        try super.init(name: "square")
    }
    init(named: String) throws {
        side = 1
        try super.init(name: named)
    }
}
final class Account {
    var owner: String
    var balance: Int
    init(owner: String, balance: Int) throws {
        self.owner = owner
        guard balance >= 0 else { throw BadInput() }
        self.balance = balance
    }
}
func make(_ side: Int) -> String {
    do {
        let s = try Square(side: side)
        return "\(s.name) \(s.side) \(s.tags)"
    } catch {
        return "bad side \(side)"
    }
}
func demo() {
    print(make(3))
    print(make(-1))
    print((try? Square(named: ""))?.name ?? "no name")
    print((try? Square(named: "sq"))?.name ?? "no name")
    let a = try? Account(owner: "ann", balance: 10)
    print(a?.balance ?? -1)
    let b = try? Account(owner: "bob", balance: -5)
    print(b?.balance ?? -1)
    do {
        let shapes = [try Shape(name: "a"), try Shape(name: "b")]
        print(shapes.count)
        _ = try Shape(name: "")
    } catch {
        print("caught")
    }
}
demo()
