// What is assigned to a part of an array or dictionary comes from a call that
// makes it grow, and so moves it.
struct P { var a = 0; var xs = [1]; mutating func add(_ n: Int) { a += n } }
var arr = [1, 2, 3], ps = [P(), P()], d = ["k": [1, 2]], names = ["a", "b"], e = ["k": P()]
func grow() -> Int { for i in 0..<100 { arr.append(i); ps.append(P()); d["k", default: []].append(i); names.append("n\(i)"); d["\(i)"] = []; e["\(i)"] = P() }; return 5 }
func word() -> String { _ = grow(); return "w\(arr.count)" }
arr[0] = grow(); print(arr[0], arr.count)
arr[1] += grow(); print(arr[1], arr.count)
ps[0].a = grow(); print(ps[0].a)
ps[0].a += grow(); print(ps[0].a)
ps[1].xs[0] = grow(); print(ps[1].xs)
ps[1].xs[0] += grow(); print(ps[1].xs)
ps[1].add(grow()); print(ps[1].a)
ps[1].xs.append(grow()); print(ps[1].xs)
d["k"]![0] = grow(); print(d["k"]![0], d["k"]!.count)
d["k"]![1] += grow(); print(d["k"]![1])
d["k", default: []][0] += grow(); print(d["k"]![0])
e["k"]!.a = grow(); print(e["k"]!.a)
e["k"]?.a += grow(); print(e["k"]!.a)
e["k", default: P()].add(grow()); print(e["k"]!.a)
names[0] = word(); print(names[0], names.count)
names[0] += word(); print(names[0])
func io(_ x: inout Int, _ n: Int) { x += n }
io(&arr[2], grow()); print(arr[2])
io(&ps[1].xs[0], grow()); print(ps[1].xs)
io(&d["k"]![0], grow()); print(d["k"]![0])
