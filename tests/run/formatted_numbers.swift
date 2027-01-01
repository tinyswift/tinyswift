// Numbers as text for people.
import Foundation
print(1234567.formatted(), (-12).formatted(), 1234.5678.formatted(), (1.0 / 3).formatted(), (-8.0).formatted(), 0.5.formatted(), [1000, 20].map { $0.formatted() })
print(["a"].formatted(), ["a", "b"].formatted(), ["a", "b", "c"].formatted())
print(Double.pi.formatted(.number.precision(.fractionLength(2))), 1234.5.formatted(.number.grouping(.never)), 2.0.formatted(.number.precision(.fractionLength(1...3))))
print(0.256.formatted(.percent), 25.formatted(.percent), 0.5.formatted(.percent.precision(.fractionLength(1))))
print(1234.5.formatted(.currency(code: "GBP")), (-3).formatted(.currency(code: "EUR")), 99.formatted(.number.precision(.fractionLength(2))))
