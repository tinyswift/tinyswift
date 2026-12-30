// `catch` and `switch` with the cases of an error's enum.
enum X: Error { case a(Int), b }
struct Y: Error {}
func t(_ k: Int) throws { if k == 0 { throw X.a(3) }; if k == 1 { throw X.b }; if k == 2 { throw Y() } }
for k in 0..<4 {
    do { try t(k); print("fine") }
    catch let X.a(n) { print("a", n) }
    catch _ as Y { print("y") }
    catch { print("else", error) }
}
let e: any Error = X.a(5)
switch e { case X.a(let n): print(n)
default: print("other") }
if case X.b = e { print("b") } else { print("not b") }
