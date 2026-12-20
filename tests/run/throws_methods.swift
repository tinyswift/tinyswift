struct Empty: Error {}

struct Stack {
    var items: [Int] = []
    mutating func push(_ x: Int) { items.append(x) }
    mutating func pop() throws -> Int {
        if items.isEmpty {
            throw Empty()
        }
        return items.removeLast()
    }
    func peek() throws -> Int {
        guard let x = items.last else { throw Empty() }
        return x
    }
}

class Account {
    var balance: Int = 0
    func withdraw(_ n: Int) throws {
        if n > balance {
            throw Empty()
        }
        balance -= n
    }
}

func firstOr<T>(_ xs: [T], _ f: (T) -> Bool) throws -> T {
    for x in xs where f(x) {
        return x
    }
    throw Empty()
}

var s = Stack()
s.push(1)
s.push(2)
do {
    print(try s.peek())
    print(try s.pop())
    print(try s.pop())
    print(try s.pop())
} catch {
    print("stack empty")
}
let a = Account()
a.balance = 10
do {
    try a.withdraw(4)
    try a.withdraw(7)
} catch {
    print("insufficient, balance \(a.balance)")
}
let g: Int? = try? firstOr([1, 2, 3]) { $0 > 1 }
let h: String? = try? firstOr(["a"]) { $0 == "b" }
print(g ?? 0, h ?? "none")
s.push(5)
let total = try s.peek() + 1
print(total)
