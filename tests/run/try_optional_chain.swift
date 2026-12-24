// `try` on the value an optional chain starts from.
struct E: Error {}
struct P { var name: String; var next: P2? }
struct P2 { var n: Int }
func mk(_ ok: Bool) throws -> P? {
    if !ok { throw E() }
    return P(name: "x", next: P2(n: 4))
}
func run() throws {
    print(try mk(true)?.name ?? "-")
    print(try mk(true)?.next?.n ?? 0)
    print((try? mk(false))?.name ?? "none")
}
try run()
