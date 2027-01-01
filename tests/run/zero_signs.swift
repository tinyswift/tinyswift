// The signs of zeros in `abs`, `min` and `max`.
@inline(never) func absolute(_ x: Double) -> Double { return abs(x) }
@inline(never) func absolute(_ x: Float) -> Float { return abs(x) }
@inline(never) func least(_ a: Double, _ b: Double) -> Double { return min(a, b) }
@inline(never) func most(_ a: Double, _ b: Double) -> Double { return max(a, b) }
let (plus, minus) = (0.0, -0.0)
print(absolute(plus), absolute(minus), absolute(-1.5), absolute(2.5))
print(absolute(Float(0)), absolute(-Float(0)), absolute(Float(-2)))
print(plus.magnitude, minus.magnitude)
print(least(plus, minus), least(minus, plus), most(plus, minus), most(minus, plus))
print(absolute(Double.nan), absolute(-Double.infinity))
print(1 / absolute(plus), 1 / absolute(minus))
