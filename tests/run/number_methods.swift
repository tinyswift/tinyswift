// Number methods and Foundation's math functions.

import Foundation

let values = [2.5, -2.5, 0.5, -0.5, 1.4999, 0.49999999999999994, -0.3, 7.0]
for v in values {
    print(v, v.rounded(), v.rounded(.toNearestOrEven), v.rounded(.up), v.rounded(.down), v.rounded(.towardZero),
        v.rounded(.awayFromZero))
}
print(floor(2.7), ceil(2.1), round(-2.5), trunc(-2.7), sqrt(16.0))
print((2.0).squareRoot(), Int((9.99).rounded()))
print(10.5.truncatingRemainder(dividingBy: 3), (-7.25).truncatingRemainder(dividingBy: 2))
print(1e20.truncatingRemainder(dividingBy: 3), 5.0.truncatingRemainder(dividingBy: -3))
let zero = 0.0
let nan = zero / zero
let inf = Double.infinity
print(nan.isNaN, inf.isInfinite, inf.isFinite, 1.5.isFinite, zero.isZero)
print((-3.5).magnitude, 2.25.description, 42.description)
print(12.isMultiple(of: 4), 12.isMultiple(of: 5), 0.isMultiple(of: 0), 7.isMultiple(of: -1))
print((-9).signum(), 0.signum(), 9.signum())
let qr = 17.quotientAndRemainder(dividingBy: 5)
print(qr.quotient, qr.remainder, (-17).quotientAndRemainder(dividingBy: 5))
print(String(255, radix: 16), String(255, radix: 16, uppercase: true), String(-10, radix: 2))
