// Classes own noncopyable stored properties.
struct Token: ~Copyable {
    var n: Int
    init(_ n: Int) { self.n = n; print("open", n) }
    borrowing func show() { print("token", n) }
    mutating func bump() { n += 1 }
    consuming func close() { print("close", n); discard self }
    deinit { print("deinit", n) }
}
func look(_ t: borrowing Token) -> Int { return t.n }
func edit(_ t: inout Token) { t.n *= 2 }
func swapIn(_ t: inout Token) { t = Token(9) }
final class Holder {
    var token = Token(1)
    var spare: Token?
    let fixed: Token
    init(_ n: Int) { fixed = Token(n) }
    func replace(_ n: Int) { token = Token(n) }
    func work() { token.bump(); token.show(); edit(&token); print(look(token), token.n) }
}
func f() {
    let h = Holder(7)
    h.work()
    h.replace(3)
    h.token.show()
    h.token.n = 20
    swapIn(&h.token)
    h.token.show()
    h.spare = Token(5)
    if let t = h.spare.take() { t.close() }
    print(h.spare == nil)
    h.fixed.show()
    print("end")
}
f()
enum Conn: ~Copyable { case idle, open(Int) }
struct File: ~Copyable { let fd: Int; init(_ fd: Int) { self.fd = fd }; deinit { print("close", fd) } }
enum Bad: Error { case bad }
class Store {
    var file: File
    var conn: Conn
    init(_ n: Int) throws {
        file = File(n)
        if n < 0 { throw Bad.bad }
        conn = .open(n)
    }
    var fd: Int { file.fd }
    func state() { switch conn { case .idle: print("idle"); case .open(let k): print("open", k) } }
    func park() { conn = .idle }
}
final class Cell<T> { var v: T; var f = File(50); init(_ v: T) { self.v = v } }
actor Keeper { var f = File(60); func swap() { f = File(61) }; func fd() -> Int { return f.fd } }
func stores() {
    do {
        let s = try Store(3)
        s.state(); s.park(); s.state(); print(s.fd)
        s.file = File(4)
        print(try Store(-1).fd)
    } catch { print("caught") }
}
stores()
func g() { let c = Cell("x"); c.f = File(51); print(c.v, c.f.fd); let fs = [Cell("a"), Cell("b")]; fs[1].f = File(52); print(fs[1].f.fd) }
g()
let k = Keeper()
await k.swap()
print(await k.fd())
