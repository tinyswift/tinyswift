// Reference counting around stores into fresh objects, calls that borrow,
// and copy-on-write mutations of a global array (what the optimizer's
// load forwarding and retain/release pairing touch).
var destroyed = 0

final class Node {
    var left: Node?
    var right: Node?
    let tag: Int

    init(_ left: Node?, _ right: Node?, _ tag: Int) {
        self.left = left
        self.right = right
        self.tag = tag
    }

    deinit {
        destroyed += 1
    }

    func check() -> Int {
        var n = tag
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
        return Node(nil, nil, 1)
    }
    return Node(make(depth - 1), make(depth - 1), depth)
}

struct Point {
    var x: Double
    var y: Double
}

var points = [Point(x: 1, y: 2), Point(x: 3, y: 4)]

func step() {
    let copy = points
    points[0].x += points[1].y
    points[1].y -= points[0].x
    points[0].y = points[0].x * 2
    print(copy[0].x, points[0].x, points[0].y, points[1].y)
}

do {
    let t = make(4)
    print(t.check())
    t.left = t.right
    print(t.check(), destroyed)
    t.right = nil
    print(t.check(), destroyed)
}
print(destroyed)
step()
step()
