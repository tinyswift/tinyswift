// Event sourcing: protocols with associated types, any, opaque results, key paths, result builders.
protocol Event { associatedtype State; static var name: String { get }; func apply(to s: inout State) }
struct Account: CustomStringConvertible { var owner = "", balance = 0, history: [String] = []; var description: String { "\(owner): \(balance) \(history)" } }
struct Opened: Event { static let name = "opened"; let owner: String; func apply(to s: inout Account) { s.owner = owner } }
struct Moved: Event { static let name = "moved"; let amount: Int; func apply(to s: inout Account) { s.balance += amount } }
struct AnyEvent<S> { let name: String; private let run: (inout S) -> Void; init<E: Event>(_ e: E) where E.State == S { name = E.name; run = e.apply }; func apply(to s: inout S) { run(&s) } }
@resultBuilder enum Events<S> { static func buildExpression<E: Event>(_ e: E) -> [AnyEvent<S>] where E.State == S { [AnyEvent(e)] }
    static func buildBlock(_ p: [AnyEvent<S>]...) -> [AnyEvent<S>] { p.flatMap { $0 } }; static func buildOptional(_ p: [AnyEvent<S>]?) -> [AnyEvent<S>] { p ?? [] }
    static func buildEither(first p: [AnyEvent<S>]) -> [AnyEvent<S>] { p }; static func buildEither(second p: [AnyEvent<S>]) -> [AnyEvent<S>] { p }; static func buildArray(_ p: [[AnyEvent<S>]]) -> [AnyEvent<S>] { p.flatMap { $0 } } }
final class Store<S> { private(set) var state: S; private var log: [AnyEvent<S>] = []; private var watchers: [(S, S) -> Void] = []; init(_ s: S) { state = s }
    func send(@Events<S> _ make: () -> [AnyEvent<S>]) { let old = state; for e in make() { e.apply(to: &state); log.append(e) }; watchers.forEach { $0(old, state) } }
    func watch<V: Equatable>(_ k: KeyPath<S, V>, _ f: @escaping (V) -> Void) { watchers.append { if $0[keyPath: k] != $1[keyPath: k] { f($1[keyPath: k]) } } }
    func replay(from s: S, upTo n: Int = .max) -> S { log.prefix(n).reduce(into: s) { $1.apply(to: &$0) } }; var names: some Collection<String> { log.map(\.name) } }
let store = Store(Account()); store.watch(\.balance) { print("balance", $0) }; store.watch(\.owner) { print("owner", $0) }
let bonus = true; store.send { Opened(owner: "Ann"); Moved(amount: 50); if bonus { Moved(amount: 5) }; for i in 1...2 { Moved(amount: -i) } }
store.send { if !bonus { Moved(amount: 1) } else { Opened(owner: "Bob") } }; print(store.state, store.names.count, store.replay(from: Account(), upTo: 3), store.names.joined(separator: ","))
protocol Animal { var name: String { get }; func speak() -> String }; extension Animal { func intro() -> String { "I am \(name): \(speak())" } }
struct Dog: Animal { let name: String; func speak() -> String { "Woof" } }; struct Cat: Animal { var name: String { "Tom" }; func speak() -> String { "Meow" } }
let zoo: [any Animal] = [Dog(name: "Rex"), Cat()]; for a in zoo { print(a.intro(), type(of: a)) }; func loudest(_ xs: [any Animal]) -> (any Animal)? { xs.max { $0.speak().count < $1.speak().count } }; print(loudest(zoo)?.name ?? "-")
func twice(_ a: some Animal) -> String { a.speak() + a.speak() }; print(zoo.map { twice($0) })
