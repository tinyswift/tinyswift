// Foundation's decimal numbers, and numbers as text.
import Foundation

let price = Decimal(string: "19.99")!
let total = price * 3 + 0.03
print(price, total, -total, Decimal(1) / Decimal(3))
print(Decimal(0.1) + Decimal(0.2) == Decimal(string: "0.3")!, Decimal(12.5), Decimal(1200), Decimal(string: "abc") == nil)
print(price < total, max(price, total), [total, price, 1].sorted())
print(pow(Decimal(2), 100), Decimal(string: "1e-5")!, Decimal(string: "-0.50")!)
var value = Decimal(string: "2.345")!
var rounded = Decimal()
NSDecimalRound(&rounded, &value, 2, .bankers)
print(rounded)
let sum = [price, price, 0.02].reduce(0, +)
print(sum, NSDecimalNumber(decimal: sum).doubleValue)
let f = NumberFormatter()
f.numberStyle = .decimal
f.locale = Locale(identifier: "en_US")
print(f.string(from: 1234567.891)!, f.string(from: NSNumber(value: -1234))!, f.string(from: 0.12345)!)
f.maximumFractionDigits = 2
f.minimumFractionDigits = 2
print(f.string(from: 1234.5)!, f.string(from: 0.125)!, f.string(from: 0.135)!)
f.numberStyle = .percent
print(f.string(from: 0.256)!)
f.numberStyle = .currency
print(f.string(from: 1234.5)!, f.string(from: -3)!)
struct Item: Codable {
    var cost: Decimal
}
let data = try JSONEncoder().encode(Item(cost: price))
print(String(decoding: data, as: UTF8.self), try JSONDecoder().decode(Item.self, from: data).cost)
// Numbers alone are still `Double`s.
print((1.0 / 3).rounded(), 1.5 * 2, (2 * 0.5).squareRoot())
