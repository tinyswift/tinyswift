infix operator <>: AdditionPrecedence
protocol Monoid { static var unit: Self { get }; static func <> (a: Self, b: Self) -> Self }
extension Int: Monoid { static let unit = 0; static func <> (a: Int, b: Int) -> Int { a + b } }
extension Array: Monoid { static var unit: [Element] { [] }; static func <> (a: Self, b: Self) -> Self { a + b } }
extension Optional: Monoid where Wrapped: Monoid {
    static var unit: Self { nil }
    static func <> (a: Self, b: Self) -> Self {
        switch (a, b) { case let (x?, y?): x <> y; case (nil, let y): y; case (let x, nil): x }
    }
}
extension Sequence where Element: Monoid { func fold() -> Element { reduce(.unit) { $0 <> $1 } } }
print([1, 2, 3].fold(), [[1], [2, 3]].fold(), [1, nil, 5].fold() as Any)
extension Sequence where Element: Monoid { func joined() -> Element { reduce(.unit, <>) } }
print([2, 3].joined(), [nil, 4].joined() as Any)
