// Number literals as arguments of generic functions.
func id<T>(_ t: T) -> T { return t }
func pair<T>(_ a: T, _ b: T) -> [T] { return [a, b] }
let a: Int32 = id(17)
let b: Double = id(3)
let c: Double? = id(4)
let d: [Double] = pair(1, 2)
let e: UInt8 = id(7) + 1
print(a, b, c ?? 0, d, e)
let f: [Double] = pair(1, 2.5)
print(f)
let g: Double = 2.5
print(pair(1, g), pair(g, 2), pair(1, 0.5), max(1, g))
func half<T: BinaryFloatingPoint>(_ x: T) -> T { return x / 2 }
let h: Float = half(3)
print(h, half(3) as Double)
struct W<T> { var t: T; init(_ t: T) { self.t = t } }
let w: W<Double> = W(3)
print(w.t)
