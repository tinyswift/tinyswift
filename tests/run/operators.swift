struct V: Comparable {
    var x: Int
    var y: Int

    static func + (lhs: V, rhs: V) -> V {
        return V(x: lhs.x + rhs.x, y: lhs.y + rhs.y)
    }

    static func == (lhs: V, rhs: V) -> Bool {
        return lhs.x == rhs.x && lhs.y == rhs.y
    }

    static func < (lhs: V, rhs: V) -> Bool {
        return lhs.x * lhs.x + lhs.y * lhs.y < rhs.x * rhs.x + rhs.y * rhs.y
    }
}

func * (lhs: Int, rhs: V) -> V {
    return V(x: lhs * rhs.x, y: lhs * rhs.y)
}

let a = V(x: 1, y: 2)
let b = V(x: 3, y: 4)
print(a + b, a == b, a != b, a == V(x: 1, y: 2))
print(a < b, a > b, a <= b, a >= b)
