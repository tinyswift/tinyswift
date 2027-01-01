// Vectors of numbers.
let a = SIMD4<Float>(1, 2, 3, 4)
let b: SIMD4<Float> = [5, 6, 7, 8]
print(a + b, a * 2, 2 * a, -a)
print(a * b, a / b * 2, b - a)
print((a * b).sum(), a.max(), b.min(), a.scalarCount, SIMD8<Int>.scalarCount)
var c = a
c += b
c *= 2
c[0] = 9
c.y = 1
print(c, c == a, c != a)
print(SIMD3(x: 1.5, y: 2, z: 3), SIMD3<Double>(repeating: 0.5), SIMD2<Int>())
print(SIMD3<Double>.zero, SIMD2<Int>.one)
print(a.x, a.w, a.indices)

// Masks.
let m = a .< SIMD4(repeating: 2.5)
print(m[0], m[3], any(m), all(m), any(a .> b), all(a .<= b))
let n = m .| (a .== 4)
print(n[0], n[2], n[3], (.!n)[2], (m .& n)[3], (m .^ n)[3])
print(a.replacing(with: 0, where: m), a.replacing(with: b, where: .!m))
var d = a
d.replace(with: -1, where: a .>= 3)
print(d)
for i in m.indices where m[i] { print(i) }

// Integers.
let i = SIMD4<Int32>(7, 8, Int32.max, -3)
print(i &+ 1, i &* 2, i / 2, i % 2, i & 1, i | 8, i ^ i, ~i, i &<< 1, i &>> 1)
print(i.wrappedSum(), SIMD4<Int8>(truncatingIfNeeded: i), SIMD4<UInt8>(truncatingIfNeeded: SIMD4(1, 2, 300, -1)))

// Parts, and longer ones.
let e = SIMD8<Int>(1, 2, 3, 4, 5, 6, 7, 8)
print(e.lowHalf, e.highHalf, e.evenHalf, e.oddHalf)
print(SIMD4(lowHalf: SIMD2(1, 2), highHalf: SIMD2(3, 4)), SIMD4(SIMD3(1, 2, 3), 4), SIMD3(SIMD2(1, 2), 3))
var big = SIMD16<UInt8>((0..<16).map { UInt8($0) })
big[15] = 200
big.lowHalf = SIMD8(repeating: 1)
print(big, big.wrappedSum(), big.max())
print(SIMD32<Int16>(repeating: 3).wrappedSum(), SIMD64<UInt16>((0..<64).map { UInt16($0) }).max())

// Calculations.
let v = SIMD3<Double>(1, 4, 9)
print(v.squareRoot(), (v / 2).rounded(.up), v.addingProduct(2, v))
print(pointwiseMin(a, SIMD4(4, 3, 2, 1)), pointwiseMax(a, SIMD4(4, 3, 2, 1)))
print(a.clamped(lowerBound: SIMD4(repeating: 2), upperBound: SIMD4(repeating: 3)))

func dot<V: SIMD>(_ a: V, _ b: V) -> V.Scalar where V.Scalar: FloatingPoint {
    return (a * b).sum()
}
print(dot(v, v), dot(a, b))

struct Body: Hashable {
    var place: SIMD2<Double>
    var speed: SIMD2<Double>
    mutating func step(_ t: Double) { place += speed * t }
}
var body = Body(place: [0, 1], speed: [2, 0.5])
for _ in 0..<4 { body.step(0.5) }
print(body.place, Set([body, body]).count)
let column = [SIMD2(1, 2), SIMD2(3, 4)]
print(column.reduce(.zero, &+), column)
