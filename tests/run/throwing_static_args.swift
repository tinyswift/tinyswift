// A static method (named or `.implicit`) whose argument throws.
struct Failure: Error {}

struct Node {
    let depth: Int
    static func leaf(_ n: Int) -> Node {
        return Node(depth: n)
    }
    static func pair(_ a: Node, _ b: Node) -> Node {
        return Node(depth: max(a.depth, b.depth) + 1)
    }
}

func value(_ n: Int) throws -> Int {
    if n > 9 {
        throw Failure()
    }
    return n
}

func make(_ n: Int) throws -> Node {
    return .leaf(try value(n))
}

func both(_ a: Int, _ b: Int) throws -> Node {
    return .pair(try make(a), Node.leaf(try value(b)))
}

print(try both(2, 5).depth)
let q: Node? = .leaf(try value(7))
print(q!.depth)
do {
    print(try both(1, 10).depth)
} catch {
    print("failed")
}
