final class Node {
    let left: Node?
    let right: Node?

    init(_ left: Node?, _ right: Node?) {
        self.left = left
        self.right = right
    }

    func check() -> Int {
        var n = 1
        if let l = left {
            n += l.check()
        }
        if let r = right {
            n += r.check()
        }
        return n
    }
}

func make(_ depth: Int) -> Node {
    if depth == 0 {
        return Node(nil, nil)
    }
    return Node(make(depth - 1), make(depth - 1))
}

var total = 0
for _ in 0..<20 {
    total += make(18).check()
}
print(total)
