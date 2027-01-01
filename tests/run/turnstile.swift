// State machine, enums with payloads and pattern matching everywhere.
enum Event: Equatable { case coin(Int), push, tick(seconds: Double), reset(reason: String?) }
enum State: Hashable, CustomStringConvertible { case locked(credit: Int), open(since: Double); indirect case broken(State, String)
    var description: String { switch self { case .locked(credit: 0): "locked"; case .locked(let c): "locked+\(c)"; case .open(let s) where s > 1: "open late"; case .open: "open"; case let .broken(s, why): "broken(\(s), \(why))" } } }
struct Machine { private(set) var state: State = .locked(credit: 0) { didSet { if state != oldValue { history.append(state) } } }; private(set) var history: [State] = []
    mutating func handle(_ e: Event) { switch (state, e) {
    case (.broken, .reset(reason: _?)): state = .locked(credit: 0)
    case (.broken, _), (.locked, .tick), (.open, .coin): break
    case let (.locked(c), .coin(n)) where c + n >= 3: state = .open(since: 0)
    case let (.locked(c), .coin(n)): state = .locked(credit: c + n)
    case (.locked(credit: let c), .push): state = .broken(.locked(credit: c), "forced")
    case (.open(let s), .tick(let d)): state = .open(since: s + d)
    case (.open, .push), (_, .reset): state = .locked(credit: 0) } } }
var m = Machine(); let es: [Event] = [.coin(1), .coin(2), .tick(seconds: 2), .push, .push, .reset(reason: nil), .reset(reason: "fix"), .coin(5)]
es.forEach { m.handle($0) }; print(m.history.map(\.description)); print(Set(m.history).count, m.state == .open(since: 0))
if case .open(since: let s) = m.state, s < 1 { print("just opened") }
let coins = es.compactMap { e -> Int? in if case .coin(let n) = e { n } else { nil } }; print(coins, es.contains(.push), es.filter { if case .tick = $0 { return true }; return false }.count)
for case .coin(let n) in es where n > 1 { print("big", n) }
let grade = { (n: Int) -> Character in switch n { case 90...: "A"; case 80..<90: "B"; case ..<0: "?"; default: "C" } }; print([95, 85, 10, -1].map { String(grade($0)) }.joined())
let pt = (3, -3); switch pt { case (0, 0): print("origin"); case (let x, let y) where x == -y: print("anti", x, y); case (_, 0), (0, _): print("axis"); default: print("other") }
