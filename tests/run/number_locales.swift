// Numbers as they are written in other languages.
import Foundation

func shown(_ text: String) -> String {
    text.replacingOccurrences(of: "\u{a0}", with: "~").replacingOccurrences(of: "\u{202f}", with: "^")
}

for name in ["en_US", "en_IN", "de_DE", "fr_FR", "es_ES", "it_IT", "ja_JP"] {
    let place = Locale(identifier: name)
    print(
        name, shown(1234567.891.formatted(.number.locale(place))), shown(4321.formatted(.number.locale(place))),
        shown(0.25.formatted(.percent.locale(place))))
}
print(shown(1234.5.formatted(.currency(code: "EUR").locale(.init(identifier: "de_DE")))))
print(shown(1234.5.formatted(.currency(code: "INR").locale(.init(identifier: "en_IN")))))
print(shown((-1234.5).formatted(.currency(code: "EUR").locale(.init(identifier: "fr_FR")))))

let f = NumberFormatter()
f.numberStyle = .decimal
f.locale = Locale(identifier: "de_DE")
print(f.string(from: 1234567.25)!, f.groupingSeparator!, f.decimalSeparator!)
f.locale = Locale(identifier: "en_IN")
f.numberStyle = .currency
print(shown(f.string(from: 2500)!), f.currencyCode!)

print(7.formatted(.number.precision(.integerLength(3))), 12345.formatted(.number.precision(.integerLength(2))))
print(3.14159.formatted(.number.precision(.integerAndFractionLength(integer: 2, fraction: 1))))
print(2.5.formatted(.number.rounded(rule: .up, increment: 1)), 1.26.formatted(.number.rounded(increment: 0.5)))
print(5.0.formatted(.number.decimalSeparator(strategy: .always)))
print(UInt8(200).formatted(), Int64(-1_234_567).formatted(), Int64(5).formatted(.percent))
let us = Locale(identifier: "en_US")
print(Decimal(string: "1234.56")!.formatted(), Decimal(string: "9.5")!.formatted(.currency(code: "USD").locale(us)))
