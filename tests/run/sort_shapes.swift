// Sorting takes different routes for short, partly sorted and large arrays:
// each must keep every item, and the order of equal ones.
struct R { let k: Int; let v: Int }
var seed = 7
func rnd(_ n: Int) -> Int { seed = (seed &* 1_103_515_245 &+ 12345) & 0x7fff_ffff; return (seed / 256) % n }
func check(_ n: Int, _ m: Int, _ shape: Int) {
    var a: [R] = []
    for i in 0..<n {
        var k = rnd(m)
        if shape == 1 { k = i }
        if shape == 2 { k = n - i }
        if shape == 3 { k = i < n * 9 / 10 ? i : rnd(n) }
        if shape == 4 { k = i < n / 3 ? n - i : rnd(n) }
        a.append(R(k: k, v: i))
    }
    a.sort { $0.k < $1.k }
    var sum = 0
    for i in 0..<n { sum += a[i].v; if i > 0 && (a[i - 1].k > a[i].k || (a[i - 1].k == a[i].k && a[i - 1].v >= a[i].v)) { print("BAD", n, m, shape, i); return } }
    if sum != n * (n - 1) / 2 { print("LOST", n, m, shape) }
}
for n in [2, 3, 5, 19, 20, 21, 40, 100, 1000, 3000] { for m in [1, 2, 10, 1000, 1000000] { for s in 0..<5 { check(n, m, s) } } }

// More than 8 MiB is sorted in two halves.
typealias Row = (Int, Int, Int, Int, Int, Int, Int, Int)
struct Wide { let k: Int; let v: Int; let x: Row; let y: Row; let z: Row }
func checkWide(_ n: Int, _ sorted: Int) {
    var a: [Wide] = []
    for i in 0..<n {
        let row = (i, 1, 2, 3, 4, 5, 6, 7)
        a.append(Wide(k: i < sorted ? i : rnd(1000), v: i, x: row, y: row, z: row))
    }
    a.sort { $0.k < $1.k }
    var sum = 0
    for i in 0..<n {
        sum += a[i].z.0
        if i > 0 && (a[i - 1].k > a[i].k || (a[i - 1].k == a[i].k && a[i - 1].v >= a[i].v)) { print("BAD wide", i); return }
    }
    if sum != n * (n - 1) / 2 { print("LOST wide", n) }
}
checkWide(42_000, 0)
checkWide(42_000, 38_000)

var u: [UInt8] = []; var i4: [Int32] = []; var d: [Double] = []; var st: [String] = []; var big: [(Int)] = []
for _ in 0..<1000 { u.append(UInt8(rnd(256))); i4.append(Int32(rnd(100000)) - 50000); d.append(Double(rnd(1000)) / 7); st.append("s\(rnd(500))"); big.append(rnd(99)) }
let us = u.sorted(); let is4 = i4.sorted(by: >); let ds = d.sorted(); let ss = st.sorted()
for i in 1..<1000 { if us[i - 1] > us[i] || is4[i - 1] < is4[i] || ds[i - 1] > ds[i] || ss[i - 1] > ss[i] { print("bad", i) } }
struct Big { let a: String; let b: Int; let c: Double; let d: [Int]; let e: Int }
var bs: [Big] = []
for i in 0..<300 { bs.append(Big(a: "n\(rnd(50))", b: i, c: 0.5, d: [i], e: rnd(9))) }
func by(_ f: (Big, Big) -> Bool) -> [Big] { bs.sorted(by: f) }
let q = by { $0.a != $1.a ? $0.a < $1.a : $0.e < $1.e }
for i in 1..<300 { if q[i - 1].a > q[i].a || q[i].d[0] != q[i].b { print("bad big", i) } }
var junk = Array(0..<3000)
var c = 0
junk.sort { _, _ in c += 1; return c % 3 == 0 }
print(junk.sorted() == Array(0..<3000), "done")
