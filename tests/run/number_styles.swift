// Signs, digits that matter, and short and scientific numbers.
import Foundation

func show(_ x: Any) { print(x) }
// Styles.
show(1234567.formatted(.number.grouping(.never)))
show(5.formatted(.number.sign(strategy: .always())))
show(0.formatted(.number.sign(strategy: .always(includingZero: false))))
show((-5).formatted(.number.sign(strategy: .never)))
show(3.14159.formatted(.number.precision(.significantDigits(3))))
show(1234.5.formatted(.number.precision(.significantDigits(2))))
show(0.00123456.formatted(.number.precision(.significantDigits(2...4))))
show(1234.formatted(.number.notation(.compactName)))
show(15_300_000.formatted(.number.notation(.compactName)))
show(999.formatted(.number.notation(.compactName)))
show(0.5.formatted(.number.scale(10)))
show(12345.678.formatted(.number.notation(.scientific).precision(.fractionLength(2))))
show(2.5.formatted(.number.precision(.fractionLength(3))))
show(0.5.formatted(.percent.precision(.fractionLength(1))))
show(0.256.formatted(.percent.sign(strategy: .always())))
show((-1500).formatted(.number.notation(.compactName)))
show(999_950.formatted(.number.notation(.compactName)))
show(0.formatted(.number.notation(.scientific)))
show(0.0.formatted(.number.precision(.significantDigits(3))))
show(99.96.formatted(.number.precision(.significantDigits(3))))
show(1234567.formatted(.number.notation(.compactName).precision(.fractionLength(2))))
