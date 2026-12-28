// Values and classes that hold each other, made from generic types.
class Holder<T> {
    var value: T
    init(_ value: T) {
        self.value = value
    }
}

struct List<T> {
    var next: Holder<List<T>>?
    var item: T
}

enum Tree<T> {
    case leaf(T)
    case branch(Holder<Tree<T>>, Holder<Tree<T>>)
}

func sum(_ tree: Tree<Int>) -> Int {
    switch tree {
    case .leaf(let n): return n
    case .branch(let l, let r): return sum(l.value) + sum(r.value)
    }
}

let last = List<Int>(next: nil, item: 1)
let first = List<Int>(next: Holder(last), item: 2)
print(first.item, first.next!.value.item, first.next!.value.next == nil)

let pair = Tree<Int>.branch(Holder(.leaf(3)), Holder(.leaf(4)))
print(sum(.branch(Holder(pair), Holder(.leaf(5)))))
