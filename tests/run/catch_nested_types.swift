actor Bank {
    enum Failure: Error {
        case bad(needed: Int)
    }
}
func f() throws { throw Bank.Failure.bad(needed: 3) }
do { try f() } catch Bank.Failure.bad(let n) { print("need", n) } catch { print("other") }
let e1: any Error = Bank.Failure.bad(needed: 4)
switch e1 { case Bank.Failure.bad(let n): print(n); default: print("d") }
