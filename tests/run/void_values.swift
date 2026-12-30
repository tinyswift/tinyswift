// `()` is a value: the empty tuple, also what a function without a result
// gives.
func hello(_ n: Int) { print("hello", n) }
func unit() -> () { return () }
func again() -> Void { return hello(0) }
let x: () = ()
let y = hello(1)
var z: Void = unit()
z = hello(2)
z = ()
print(x, y, z, hello(3), again())
print("in text: \(x) \(hello(4))")

// In collections, optionals and tuples.
var all: [()] = [(), hello(5), y]
all.append(())
all.append(hello(6))
print(all.count, all, all[0])
var named: [String: Void] = ["a": ()]
named["b"] = ()
named["c"] = hello(7)
print(named.count, named["a"] != nil, named["z"] == nil, named["a"]!)
let some: ()? = hello(8)
if let v = some { print("some", v) }
let none: Void? = nil
print(none == nil, some != nil)
let pair = (1, ())
print(pair, pair.1)
let (n, u) = (2, hello(9))
print(n, u)

// Generic code.
func same<T>(_ v: T) -> T { v }
struct Box<T> {
    var v: T
    func map<R>(_ f: (T) -> R) -> Box<R> { Box<R>(v: f(v)) }
}
enum Outcome<T> { case done(T), failed }
print(same(()), same(hello(10)))
print(Box(v: ()).v, Box(v: 3).map { hello($0) }.v)
let r: Result<Void, any Error> = .success(())
switch r {
case .success(let v): print("success", v)
case .failure: print("failure")
}
if case .done = Outcome<Void>.done(()) { print("done") }
func ignore<T, R>(_ v: T, _ f: (T) -> R) -> R { f(v) }
ignore(4) { hello($0) }
let ran = ignore(5) { hello($0) }
print(ran)
print([1, 2].map { hello($0) }.count)
print([1, 2].map { _ in () })

// Closures and function types.
let c: () -> Void = { () }
let d: () -> () = c
c()
d()
let e = { (n: Int) -> Void in hello(n) }
print(e(11))
let actions: [String: () -> Void] = ["x": { hello(12) }]
let maybe: Void? = actions["x"]?()
print(maybe != nil, actions["y"]?() == nil)
func twice(_ f: () -> Void) { f(); f() }
twice { _ = unit() }

// Parameters, properties and defaults.
func take(_ v: Void, _ w: () = ()) -> Int { 1 }
print(take(()), take(hello(13), ()))
final class Holder {
    var u: () = ()
    var w: Void { hello(14) }
    static let s: Void = hello(15)
    let list: [Void] = [()]
}
let h = Holder()
print(h.u, h.w, h.list.count)
_ = Holder.s
_ = Holder.s
let t: Void = n > 1 ? hello(16) : hello(17)
print(t)
func fails() throws -> Void { hello(18) }
let tried: Void? = try? fails()
print(tried != nil)
do { let v = try fails(); print(v) } catch {}
switch x { case (): print("unit") }
switch hello(19) { case let v: print("matched", v) }
print([1, 2].reduce(()) { _, n in hello(n) })
func both() throws { print(try fails(), (try? fails()) != nil, try! fails()) }
try both()
n > 1 ? hello(20) : hello(21)
