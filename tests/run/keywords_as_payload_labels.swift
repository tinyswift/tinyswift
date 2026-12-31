// Keywords as labels of what enum cases hold.
enum Problem: Error {
    case missing(for: String)
    case range(in: Int, where: Bool)
}
func check(_ n: Int) throws(Problem) {
    if n == 0 { throw .missing(for: "zero") }
    if n > 9 { throw .range(in: n, where: true) }
}
for n in [0, 5, 12] {
    do {
        try check(n)
        print("fine", n)
    } catch {
        switch error {
        case .missing(for: let what): print("missing for", what)
        case .range(in: let m, where: let big): print("range", m, big)
        }
    }
}
if case .missing(for: "a") = Problem.missing(for: "a") { print("same") }
