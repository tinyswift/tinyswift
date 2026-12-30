// Declarations that are not available, or not on some systems.
struct S {
    var x = 1
    @available(*, unavailable, message: "use x")
    var old: Int { x }
    @available(*, unavailable) static func make() -> S { S() }
    @available(*, unavailable, renamed: "g()")
    func f(_ a: Int,
        b: Int)
        -> Int {
        a + b
    }
    func g() -> Int { x }
}
@available(*, unavailable)
func f(_ x: Int) -> Int { x }
func f(_ x: Double) -> Double { x * 2 }
@available(macOS, unavailable)
func onLinux() -> String { "here" }
@available(macOS, obsoleted: 10.15, message: "no") func old() -> Int { 3 }
class A { init(x: Int) {}
    @available(*, unavailable) required init() { fatalError() } }
@available(*, unavailable)
extension S: Equatable {}
protocol P { func p() }
struct G { @available(*, unavailable) static let gone = 5 }
print(S().g(), f(3), onLinux(), old())
