// expect-error: 8:7: binary operator '>' cannot be applied to two 'V' operands
struct V {
    var x: Int
    static func < (lhs: V, rhs: V) -> Bool {
        return lhs.x < rhs.x
    }
}
print(V(x: 1) > V(x: 2))
