// expect-error: 7:8: type 'M' does not conform to protocol 'Maker'
protocol Maker {
    associatedtype Out: Equatable
    func make() -> Out
}
struct Thing {}
struct M: Maker {
    func make() -> Thing { Thing() }
}
