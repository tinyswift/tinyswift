// Errors of one type: `do throws(E)`, what `catch` sees, associated types.
enum Failure: Error { case late, lost(Int) }
struct Broken: Error, Equatable { var part: Int }
func load(_ n: Int) throws(Failure) -> Int {
    if n == 0 { throw .late }
    if n == 1 { throw .lost(n) }
    return n
}
func repair() throws(Broken) { throw Broken(part: 7) }
do throws(Failure) {
    print(try load(0))
} catch {
    switch error {
    case .late: print("late")
    case .lost(let k): print("lost", k)
    }
}
do throws(Failure) { throw .lost(4) } catch .late { print("late") } catch .lost(let n) { print("lost", n) }
do throws { throw Failure.late } catch { print(error) }
// What the calls throw says what `error` is.
do { print(try load(1)) } catch let e {
    let f: Failure = e
    print(f)
}
do { try repair() } catch { print(error.part) }
do { try repair() } catch where error.part == 3 { print("three") } catch { print("other", error.part) }
do { try repair(); _ = try load(0) } catch { print(error is Broken) }
do { try? repair(); _ = try load(0) } catch { print(error == .late) }
extension Failure: Equatable {}
func passedOn() throws(Broken) {
    do { try repair() } catch where error.part == 3 { print("three") }
}
do { try passedOn() } catch { print("passed on", error.part) }
protocol Loader {
    associatedtype Problem: Swift.Error
    func go() throws(Problem) -> Int
}
struct Bad: Loader { func go() throws(Broken) -> Int { throw Broken(part: 2) } }
struct Good: Loader { func go() -> Int { return 5 } }
func run<L: Loader>(_ l: L) {
    do { print(try l.go()) } catch { print("problem", error) }
}
run(Bad())
run(Good())
