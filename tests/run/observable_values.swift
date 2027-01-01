import Foundation
// Observable model, notification center-ish, async streams, Codable enums with payload, generic Result chaining, custom errors w/ associated, string formatting, OptionSet, comparable tuples, defer, labeled loops
struct Permissions: OptionSet, CustomStringConvertible { let rawValue: Int; static let read = Permissions(rawValue: 1 << 0), write = Permissions(rawValue: 1 << 1), exec = Permissions(rawValue: 1 << 2); static let all: Permissions = [.read, .write, .exec]
    var description: String { let names: [(Permissions, String)] = [(.read, "r"), (.write, "w"), (.exec, "x")]; return names.map { contains($0.0) ? $0.1 : "-" }.joined() } }
var p: Permissions = [.read]; p.insert(.exec); print(p, p.union(.write) == .all, p.subtracting(.read), Permissions.all.symmetricDifference(p), p.isSuperset(of: .exec))
enum Shape: Codable, Equatable { case circle(radius: Double), rect(w: Double, h: Double), empty
    var area: Double { switch self { case .circle(let r): .pi * r * r; case let .rect(w, h): w * h; case .empty: 0 } } }
let shapes: [Shape] = [.circle(radius: 1), .rect(w: 2, h: 3), .empty]; let e = JSONEncoder(); e.outputFormatting = .sortedKeys
let js = String(decoding: try e.encode(shapes), as: UTF8.self); print(js, try JSONDecoder().decode([Shape].self, from: Data(js.utf8)) == shapes, String(format: "%.3f", shapes.map(\.area).reduce(0, +)))
final class Observable<Value> { typealias Token = UUID; private var subs: [Int: (Value) -> Void] = [:]; private var id = 0; var value: Value { didSet { for k in subs.keys.sorted() { subs[k]?(value) } } }; init(_ v: Value) { value = v }
    @discardableResult func subscribe(now: Bool = false, _ f: @escaping (Value) -> Void) -> () -> Void { id += 1; let k = id; subs[k] = f; if now { f(value) }; return { [weak self] in self?.subs[k] = nil } }
    func map<U>(_ f: @escaping (Value) -> U) -> Observable<U> { let o = Observable<U>(f(value)); subscribe { [weak o] in o?.value = f($0) }; return o } }
let name = Observable("ann"); let up = name.map { $0.uppercased() }; var seen: [String] = []; let cancel = up.subscribe(now: true) { seen.append($0) }; name.value = "bob"; name.value += "by"; cancel(); name.value = "zed"; print(seen, up.value)
func numbers(_ n: Int) -> AsyncStream<Int> { AsyncStream { c in for i in 1...n { c.yield(i) }; c.finish() } }
var total = 0; for await x in numbers(5) where x % 2 == 1 { total += x }; print(total, await numbers(4).map { $0 * $0 }.reduce(0, +))
struct Timeout: Error {}; func retry<T>(_ n: Int, _ op: (Int) async throws -> T) async throws -> T { var last: any Error = Timeout(); for i in 0..<n { do { return try await op(i) } catch { last = error } }; throw last }
print(try await retry(3) { i in if i < 2 { throw Timeout() }; return "ok \(i)" }); do { _ = try await retry(2) { _ -> Int in throw Timeout() } } catch is Timeout { print("timeout") }
extension Result where Failure == any Error { init(async f: () async throws -> Success) async { do { self = .success(try await f()) } catch { self = .failure(error) } } }
let rr = await Result { try await retry(1) { $0 + 1 } }; print((try? rr.get()) ?? -1, rr.map { $0 * 10 })
func classify(_ n: Int) -> String { defer { seen.removeAll() }; return switch (n % 3, n % 5) { case (0, 0): "fizzbuzz"; case (0, _): "fizz"; case (_, 0): "buzz"; default: "\(n)" } }
print((1...15).map(classify).joined(separator: ","), seen.isEmpty)
let grid = ["#..", ".#.", "..#"].map(Array.init); search: for (y, row) in grid.enumerated() { for (x, c) in row.enumerated() where c == "#" && x > 0 { print("found", x, y); break search } }
protocol Animal { var name: String { get }; func speak() -> String }; extension Animal { func speak() -> String { "\(name) is silent" }; var loud: String { speak().uppercased() + "!" } }
struct Dog: Animal { let name = "Rex"; func speak() -> String { "woof" } }; struct Fish: Animal { var name: String }
let zoo: [any Animal] = [Dog(), Fish(name: "Bubbles")]; print(zoo.map(\.loud), zoo.contains { $0 is Fish }, zoo.compactMap { ($0 as? Fish)?.name }); func describe(_ a: some Animal) -> String { a.speak() }; print(zoo.map { describe($0) })
class Base { let id: Int; init(id: Int) { self.id = id }; func info() -> String { "Base \(id)" }; required init(copy o: Base) { id = o.id } }
extension Base { convenience init(text: String) { self.init(id: Int(text) ?? 0) } }
final class Sub: Base { var extra = "e"; override init(id: Int) { super.init(id: id) }; required init(copy o: Base) { extra = (o as? Sub)?.extra ?? "?"; super.init(copy: o) }; override func info() -> String { super.info() + extra } }
do { let s = Sub(text: "12"); s.extra = "!"; print(s.info(), Sub(copy: s).info()) }
