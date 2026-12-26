// Local functions in the cases of a `switch`, and right in a `do` body.
func describe(_ n: Int) -> String {
    var calls = 0
    switch n {
    case 0:
        func zero() -> String {
            calls += 1
            return "zero \(calls)"
        }
        return zero() + ", " + zero()
    case let k where k < 0:
        func negate(_ x: Int) -> Int { -x + calls }
        return "minus \(negate(k))"
    default:
        func half(_ x: Int) -> Int { x < 2 ? 0 : 1 + half(x - 2) }
        return "half of it is \(half(n))"
    }
}

print(describe(0))
print(describe(-4))
print(describe(9))
