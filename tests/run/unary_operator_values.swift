// Operators of one value as functions.
let neg: (Double) -> Double = (-)
let no: (Bool) -> Bool = (!)
print(neg(2), no(true), [1, 2].map(-), [true].map(!))
