// expect-error: 8:23: referencing instance method 'largest()' on 'Array' requires that 'Point' conform to 'Comparable'
struct Point {
    var x: Int
}
extension Array where Element: Comparable {
    func largest() -> Element? { self.max() }
}
let p = [Point(x: 1)].largest()
