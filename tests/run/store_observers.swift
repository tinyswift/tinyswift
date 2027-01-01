// Property wrappers with projected values, dynamic members and key path observers.
@propertyWrapper struct Clamped<V: Comparable> { private var v: V; let range: ClosedRange<V>
    init(wrappedValue: V, _ range: ClosedRange<V>) { self.range = range; v = min(max(wrappedValue, range.lowerBound), range.upperBound) }
    var wrappedValue: V { get { v } set { v = min(max(newValue, range.lowerBound), range.upperBound) } }
    var projectedValue: ClosedRange<V> { range } }
@dynamicMemberLookup final class Store<State> { private(set) var state: State; private var observers: [PartialKeyPath<State>: [(State) -> Void]] = [:]
    init(_ s: State) { state = s }
    subscript<T>(dynamicMember p: KeyPath<State, T>) -> T { state[keyPath: p] }
    func observe<T: Equatable>(_ p: KeyPath<State, T>, _ f: @escaping (T) -> Void) { observers[p, default: []].append { f($0[keyPath: p]) } }
    func set<T: Equatable>(_ p: WritableKeyPath<State, T>, _ v: T) { let old = state[keyPath: p]; state[keyPath: p] = v
        if old != state[keyPath: p] { observers[p]?.forEach { $0(state) } } } }
struct Player { @Clamped(0...100) var health = 120; var name = "?"; var pos = (x: 0, y: 0) }
let store = Store(Player())
store.observe(\.health) { print("health is", $0) }
store.observe(\.name) { print("name is", $0) }
store.set(\.health, 100); store.set(\.health, -5); store.set(\.name, "Ada"); store.set(\.name, "Ada")
print(store.health, store.name, store.state.$health)
func update<T>(_ v: T, _ changes: (inout T) -> Void) -> T { var c = v; changes(&c); return c }
print(update(store.state) { $0.pos.x += 3; $0.health = 55 }.pos, store.pos.x)
