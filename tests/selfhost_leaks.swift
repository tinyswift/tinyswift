// Every object is freed at the end, also when the ported compiler compiles
// this (see tests/selfhost.rs). Global variables would keep theirs.
struct P { var a: String; var b: [Int] }
func structs() { var p = P(a: "x\(1)", b: [1]); p.b.append(2); p.a += "y"; let q = p; print(p, q.a) }
func dictionaries() { var d: [String: [Int]] = [:]; d["a\(1)", default: []].append(3); d["b"] = [4]; for (k, v) in d { print(k, v) }; d["b"] = nil; print(d.count) }
enum E: Error { case bad(String) }
func failing(_ n: Int) throws -> String { if n > 1 { throw E.bad("n\(n)") }; return "ok\(n)" }
func errors() { do { print(try failing(1)); print(try failing(2)) } catch E.bad(let s) { print(s) } catch { print("?") }; print((try? failing(3)) ?? "none") }
func closures() { let xs = ["b\(1)", "a\(2)"]; print(xs.sorted().map { $0 + "!" }.joined(separator: ",")); var f: [() -> String] = []; for x in xs { f.append { x + "?" } }; for g in f { print(g()) } }
class C { var n: String; init(_ n: String) { self.n = n }; func hi() -> String { return n } }
class D: C { override func hi() -> String { return super.hi() + "d" } }
func classes() { let cs: [C] = [C("c\(1)"), D("d\(2)")]; for c in cs { print(c.hi()) }; let o: C? = cs.last; print(o?.hi() ?? "-"); if let d = o as? D { print(d.n) } }
protocol S { var name: String { get } }
extension P: S { var name: String { a } }
func existentials() { let s: any S = P(a: "z\(3)", b: []); print(s.name); let ss: [any S] = [s, s]; print(ss.count) }
func strings() { let s = "héllo wörld"; print(s.split(separator: " "), s.uppercased(), String(s.reversed()), Array(s).count); switch s { case "a": print(1); default: print(2) } }
func loops() { for i in 0..<3 { let t = (a: "t\(i)", b: i); if i == 1 { continue }; print(t.a, t); guard i > 0 else { continue }; print("last") } }
structs()
dictionaries()
errors()
closures()
classes()
existentials()
strings()
loops()
