// `Result` from a function that may throw, compared and changed.
enum E: Error { case bad, worse(Int) }
func f(_ x: Int) throws -> Int { if x < 0 { throw E.worse(x) }; return x * 2 }
let r = Result { try f(2) }
print(r)
let s = Result(catching: { try f(-1) })
if case .failure(let e) = s { print(e) }
let t: Result<Int, any Error> = Result { try f(3) }
print((try? t.get()) ?? 0)
let u = Result<Int, any Error> { try f(4) }
switch u { case .success(let v): print(v); case .failure(let e): print(e) }
do { print(try s.get()) } catch { print("caught", error) }
print(s.flatMapError { _ in Result<Int, E>.success(7) })
let a: Result<Int, E> = .success(1)
if case .failure(let e) = s.mapError({ $0 as! E }) { print(e) }
let v = Result<Int, any Error>(catching: { 5 })
print(v.map { $0 + 1 })
func load(_ ok: Bool) -> Result<String, E> { ok ? .success("yes") : .failure(.bad) }
let all = [load(true), load(false)]
for x in all { if case .success(let s) = x { print(s) } }
print(all.compactMap { try? $0.get() })
enum G: Error, Equatable, Hashable { case no }
let q: Result<Int, G> = .success(1)
print(q == .success(1), q == .failure(.no), Set([q, .failure(.no), .success(1)]).count)
let w = Result<Int, G>.failure(.no)
print(w == .failure(.no))
extension Result { var isOK: Bool { if case .success = self { return true }; return false } }
print(w.isOK, q.isOK)
print(w == Result.failure(.no))
