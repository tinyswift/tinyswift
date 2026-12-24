// Hexadecimal floating-point literals: a hex significand and a binary
// exponent (`p`), which a hex float must have.

let epsilon = 0x1p-52
let half = 0x0.8p0
let twelve = 0x1.8p3
let maximum = 0x1.fffffffffffffp1023
let smallest = 0x1p-1074
print(epsilon, epsilon == Double.ulpOfOne, half, twelve)
print(maximum == Double.greatestFiniteMagnitude, smallest)
print(0xFF_FFp-8, 0x10)
let unit = Double(12345 >> 2) * 0x1.0p-12
print(unit)
