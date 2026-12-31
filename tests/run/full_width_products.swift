// `multipliedFullWidth(by:)`, and `T.Magnitude` as a type and a value.
func distance<T: FixedWidthInteger>(_ x: T, _ y: T) -> T.Magnitude {
    let gap: T.Magnitude = x > y ? x.magnitude &- y.magnitude : y.magnitude &- x.magnitude
    return gap
}
print(distance(UInt8(200), 30), distance(5, 12), distance(UInt16(7), 7))

func product<T: FixedWidthInteger>(_ a: T, _ b: T) {
    let r = a.multipliedFullWidth(by: b)
    print(r.high, r.low, T.Magnitude.max, T.Magnitude(truncatingIfNeeded: a))
}
product(Int8(-100), 7)
product(UInt8(200), 200)
product(Int32(-5), 6)
product(UInt32.max, 3)
product(Int.min, Int.min)
product(Int.max, -3)
product(Int64(-1), -1)
product(UInt64.max, .max)
let (high, low) = (1 << 40).multipliedFullWidth(by: 1 << 30)
print(high, low)
