// Methods that change a number, and the remainder nearest to zero.
var a = 2.5
a.negate()
print(a)
a.round()
print(a)
a.round(.up)
print(a)
a.formTruncatingRemainder(dividingBy: 2)
print(a)
a = 16
a.formSquareRoot()
print(a)
a.formRemainder(dividingBy: 3)
print(a)
var f: Float = -7.5
f.negate()
f.formRemainder(dividingBy: 2)
print(f, f.advanced(by: 1), f.distance(to: 2), f.isLess(than: 1))
f.round(.towardZero)
print(f)
var n = 3
n.negate()
print(n)
var small: Int8 = -7
small.negate()
print(small)
print(5.0.remainder(dividingBy: 2), 7.0.remainder(dividingBy: 2), (-7.5).remainder(dividingBy: 2), 0.75.remainder(dividingBy: 0.5))
print((6.5).remainder(dividingBy: -4), 1.0.remainder(dividingBy: .infinity), 1.0.remainder(dividingBy: 0).isNaN)

struct Vector: CustomStringConvertible {
    var x = 0.0, y = 0.0
    var description: String { "(\(x), \(y))" }

    static prefix func - (v: Vector) -> Vector {
        var r = v
        r.x.negate()
        r.y.negate()
        return r
    }
}
print(-Vector(x: 1, y: -2))
