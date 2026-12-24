// Foundation's String(format:): printf conversions with C's exact
// rounding (2.675 is just below 2.675 in binary, so it rounds down).

import Foundation

let price = 3.14159
print(String(format: "%.2f", price))
print(String(format: "%f|%.2f|%.1f|%.0f|%.0f|%.0f", 2.675, 2.675, 0.05, 0.5, 1.5, 2.5))
print(String(format: "%d of %d (%5.1f%%)", 3, 7, 42.857))
print(String(format: "[%5d|%-5d|%05d|%+d|% d]", 42, 42, -42, 5, 5))
print(String(format: "%x %X %#x %o", 255, 255, 255, 8))
print(String(format: "%e %.3E %g %g %g %g", 12345.678, 0.000123, 100000.0, 1000000.0, 0.0001, 3.14159))
print(String(format: "[%8.3f|%-8.2f]", -3.14159, 2.5))
print(String(format: "%.10f %.20f", 0.1, 0.1))
print(String(format: "%.3e %g %g %.0e", 5e-324, 0.0, 123456789.0, 9.5))
let total: Int32 = 12
print(String(format: "total: %d", total), String(format: "no arguments"))
for row in [(1, 2.5), (10, 30.25), (100, 0.125)] {
    print(String(format: "%4d %8.3f", row.0, row.1))
}
