// `.max` and `.zero` where the type is known, and `T.zero` in generic code.
let top: Int8 = .max
let bottom: Int = .min
let half: Double = .pi / 2
let none: UInt16 = .zero
let maybe: Int? = .max
print(top, bottom, half, none, maybe ?? 0)

func sum<T: Numeric>(_ xs: [T]) -> T {
    var total = T.zero
    for x in xs {
        total += x
    }
    return total
}

func smallest<T: FixedWidthInteger>(_ xs: [T]) -> T {
    var least = T.max
    for x in xs where x < least {
        least = x
    }
    return least
}

func isZero<T: Numeric>(_ x: T) -> Bool {
    return x * x == .zero
}

func clamp(_ n: Int, _ low: Int = .min, _ high: Int = .max) -> Int {
    return n < low ? low : n > high ? high : n
}

let empty: [Double] = []
print(sum([1, 2, 3]), sum([0.5, 0.25]), sum(empty))
print(smallest([4, 2, 9]), smallest([UInt8(7), 3]))
print(isZero(0), isZero(1.5), clamp(5), clamp(5, 7), clamp(5, 0, 3))
print(3 == .max, UInt8(255) == .max)
