struct Stack<Element> {
    var items: [Element] = []

    var count: Int {
        return items.count
    }

    var top: Element? {
        return items.last
    }

    mutating func push(_ x: Element) {
        items.append(x)
    }

    mutating func pop() -> Element? {
        return items.popLast()
    }
}

struct Pair<A, B> {
    var first: A
    var second: B

    func swapped() -> Pair<B, A> {
        return Pair<B, A>(first: second, second: first)
    }
}

enum Either<L, R> {
    case left(L)
    case right(R)

    var isLeft: Bool {
        switch self {
        case .left:
            return true
        case .right:
            return false
        }
    }
}

final class Node<T> {
    var value: T
    var next: Node<T>?

    init(_ value: T, next: Node<T>?) {
        self.value = value
        self.next = next
    }
}

func total<T>(_ list: Node<T>?, _ f: (T) -> Int) -> Int {
    var n = list
    var sum = 0
    while let node = n {
        sum += f(node.value)
        n = node.next
    }
    return sum
}

var s = Stack<Int>()
s.push(1)
s.push(2)
s.push(3)
print(s.count, s.top ?? -1, s.pop() ?? -1, s.count)
print(s)

var words = Stack<String>()
words.push("hi")
print(words.top ?? "none", words.items)

let p = Pair(first: 1, second: "one")
print(p, p.swapped())
print(p.swapped().first)

let e: Either<Int, String> = .left(5)
let f = Either<Int, String>.right("x")
print(e.isLeft, f.isLeft)

let list = Node(1, next: Node(2, next: Node(3, next: nil)))
print(total(list) { $0 * 10 })
let strs = Node("ab", next: Node("cde", next: nil))
print(total(strs) { $0.count })

let nested = Stack<[Int]>(items: [[1], [2, 3]])
print(nested)
let pp = Pair<Pair<Int, Int>, Bool>(first: Pair(first: 1, second: 2), second: true)
print(pp.first.second, pp)
print(list)
print(e, f)
let opt: Pair<Int, Bool>? = Pair(first: 3, second: false)
print(opt!)
