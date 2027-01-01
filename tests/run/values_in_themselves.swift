// Values that go into a part of themselves: what is stored is what they were
// before.
struct D { var name: String; var kids: [D]?; var list: [D] = []
    func depth(_ n: Int = 0) -> Int { n > 50 ? n : (list + (kids ?? [])).map { $0.depth(n + 1) }.max() ?? n } }
var a = D(name: "a", kids: []); a.kids?.append(D(name: "b", kids: [])); let before = a; a.kids?[0].kids?.append(before); print("opt opt", a.depth())
var b = D(name: "a", kids: []); b.list.append(D(name: "b")); b.list[0].list.append(b); print("list list", b.depth())
var c = D(name: "a", kids: []); c.list.append(c); print("list", c.depth()); c.list[0] = c; print("set", c.depth())
var e = D(name: "a", kids: []); let e1 = e; e.kids?.append(e1); print("opt", e.depth()); let e2 = e; e.kids?[0] = e2; print("opt set", e.depth())
e.kids![0].kids!.append(e); print("force", e.depth()); e.kids![0].list.insert(e, at: 0); print("insert", e.depth())
var m = ["k": D(name: "a")]; m["k"]!.list.append(m["k"]!); print("dict", m["k"]!.depth()); let k = m["k"]!; m["k"]?.list.append(k); print("dict opt", m["k"]!.depth())
var g = [[1], [2]]; g[0].append(contentsOf: g[0]); g[1] += g[0]; print(g)
var t = (D(name: "x"), 1); t.0.list.append(t.0); print("tuple", t.0.depth()); t.0.list[0].list += t.0.list; print("+=", t.0.depth())
func local() { var a = D(name: "a", kids: []); a.kids?.append(D(name: "b", kids: [])); let before = a; a.kids?[0].kids?.append(before); print("local", a.depth()) }
local()
final class H { var d = D(name: "h", kids: []) }
let h = H(); h.d.kids?.append(D(name: "b", kids: [])); let d = h.d; h.d.kids?[0].kids?.append(d); print("class", h.d.depth()); h.d.kids![0].list.append(h.d); print(h.d.depth())
struct S { var list = [1]; var d: [String: S] = [:]; var name = "n"
    mutating func add(_ o: S) { list.append(2); print(o.list.count, list.count); name += "!"; print(o.name); d["q"] = o; print(o.d.count) }
    func depth(_ n: Int = 0) -> Int { n > 30 ? n : d.values.map { $0.depth(n + 1) }.max() ?? n } }
var s = S(); s.add(s); print(s.depth()); s.d["a"] = s; print("set", s.depth()); s.d.updateValue(s, forKey: "b"); print("update", s.depth())
s.d["a"]!.d["c"] = s; print("nested", s.depth()); let old = s; s.d["a"]?.d["c"] = old; print("nested?", s.depth()); s.d["z", default: S()].d["a"] = s; print("default", s.depth())
s.d.merge(["m": s]) { a, _ in a }; print("merge", s.depth())
var arr = [S(), S()]; arr[0].add(arr[1]); arr[0].add(arr[0]); print(arr[0].list, arr[1].list)
struct W { var arr: [S]; mutating func f() { arr[0].add(arr[0]); arr[1] = arr[0]; arr[1].list[0] = arr[0].list[1]; print(arr[0].list, arr[1].list) } }
var w = W(arr: arr); w.f()
var q = [[1], [2]]; q[0] = q[1]; q[0].append(5); print(q); q[1].append(contentsOf: q[1]); q[0] += q[1]; print(q); q.append(q[0]); q[2][0] = 9; print(q)
var y: [[[Int]]] = [[[1]]]; y[0][0] = y[0].flatMap { $0 }; y[0].append(y[0][0]); y[0][1].append(7); print(y); y.insert(y[0], at: 0); y[0][0][0] = 5; print(y)
