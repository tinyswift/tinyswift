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
struct Q {
    var p: P
    var s: String
}
indirect enum T {
    case two(String, String)
}
func join(_ a: String, _ b: String, _ c: P) -> String {
    return a + b + c.a
}
// The values already worked out when another one throws are let go of.
func halfway() {
    let n = 1
    print((try? [failing(1), failing(n + 1)]) ?? [])
    print((try? ["k\(n)": failing(0), "l\(n)": failing(3)]) ?? [:])
    print((try? join("a\(n)", failing(1), P(a: failing(2), b: [n]))) ?? "none")
    print((try? Q(p: P(a: "p\(n)", b: [n]), s: failing(4)).s) ?? "none")
    print((try? "\(failing(1)) and \(failing(5))") ?? "none")
    if let t = try? T.two("t\(n)", failing(6)) {
        print(t)
    }
    do {
        let t = try ("u\(n)", failing(7))
        print(t, try failing(1) + failing(2))
    } catch {
        print("thrown")
    }
}
structs()
dictionaries()
errors()
closures()
classes()
existentials()
strings()
loops()
halfway()
