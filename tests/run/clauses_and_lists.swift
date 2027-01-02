// Names declared again in one condition, cases as functions, lazy steps
// where an array is wanted, and tuples of literals beside other values.

func sizes(_ text: String?) -> String {
    if let text, let text = Int(text), text > 2 { return "number \(text)" }
    guard let text else { return "nothing" }
    return "text \(text)"
}
print(sizes("5"), sizes("1"), sizes("x"), sizes(nil))

struct Failure: Error {}
let given: Int? = 3
func result(_ n: Int?) -> Result<Int, Failure> { n.map(Result.success) ?? .failure(Failure()) }
if case .success(let n) = result(given) { print("success", n) }
if case .failure = result(nil) { print("failure") }

let doubled: [Int] = [1, 2, 3].lazy.map { $0 * 2 }
let big: [Int] = [1, 2, 3].lazy.filter { $0 > 1 }
let numbers: [Int] = ["1", "x"].lazy.compactMap { Int($0) }
let squares: [Int] = (1...100).lazy.map { $0 * $0 }.prefix(3).map { $0 }
print(doubled, big, numbers, squares)

struct Money: ExpressibleByIntegerLiteral, CustomStringConvertible {
    var cents: Int
    init(cents: Int) { self.cents = cents }
    init(integerLiteral value: Int) { cents = value * 100 }
    var description: String { "$\(cents / 100).\(cents % 100)" }
}
for (price, name) in [(Money(cents: 325), "tea"), (4, "cake")] { print(name, price) }

protocol Copied: AnyObject { init(copy: Self) }
final class Document: Copied {
    var words: [String]
    init(_ words: [String]) { self.words = words }
    init(copy other: Document) { words = other.words }
}
extension Copied { func clone() -> Self { Self(copy: self) } }
let first = Document(["a"])
let second = first.clone()
second.words.append("b")
print(first.words, second.words)
print(String(reflecting: "a"..."b"), String(reflecting: "a"..<"b"), "a"..."b", ["x"..<"y"])
