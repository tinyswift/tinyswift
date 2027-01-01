// Results of closures that throw one type of error, or none.
enum E: Error { case bad(Int) }
enum R<S, F: Error> { case ok(S), no(F)
    init(catching body: () throws(F) -> S) { do { self = .ok(try body()) } catch { self = .no(error) } } }
func f(_ n: Int) throws(E) -> Int { if n < 0 { throw .bad(n) }; return n }
let r = R { () throws(E) -> Int in throw .bad(3) }
switch r { case .ok(let n): print(n); case .no(.bad(let k)): print("bad", k) }
let q: R<Int, E> = R { () throws(E) -> Int in try f(-1) }
print(q)
let y = R { try f(-5) }
print(y)
let z = R { 5 }
print(z, type(of: z))
let w: R<Int, any Error> = R { try f(-5) }
print(w)
func g(_ n: Int) throws -> Int { n }
print(R { try g(3) }, R(catching: { try g(3) }))
let v: R<Int, E> = R { () throws(E) in try f(1) }
print(v)
let r2 = Result { () throws(E) -> Int in throw .bad(3) }
switch r2 { case .success(let n): print(n); case .failure(.bad(let k)): print("bad", k) }
let q2: Result<Int, E> = Result { () throws(E) -> Int in try f(-1) }
print(q2)
let z2 = Result(catching: { () throws(E) in try f(4) })
print(z2)
let y2 = Result { try f(-5) }
print(y2)
