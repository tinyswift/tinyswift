// `Optional.some` as a function, and functions whose argument is `Void`.
let some: [Int?] = [1, 2].map(Optional.some)
print(some.count, some[1]!, Optional.some(3).map { $0 + 1 }!)

protocol Parsed { static func parse(_ s: String) -> Self? }
extension Int: Parsed {
    static func parse(_ s: String) -> Int? { Int(s) }
}
extension Optional: Parsed where Wrapped: Parsed {
    static func parse(_ s: String) -> Wrapped?? { Wrapped.parse(s).map(Optional.some) }
}
func read<T: Parsed>(_ s: String, as type: T.Type) -> T? { T.parse(s) }
print(read("7", as: Int?.self)!!, read("x", as: Int?.self) == nil)

struct Step<Output> {
    let run: () -> Output
    func map<B>(_ f: @escaping (Output) -> B) -> Step<B> { Step<B> { f(run()) } }
    func then<B>(_ next: Step<B>) -> Step<B> {
        Step<B> {
            _ = run()
            return next.run()
        }
    }
}
extension Step where Output == Void {
    static func say(_ s: String) -> Step { Step { print(s) } }
    func twice() -> Step { then(self) }
}
print(Step.say("hello").twice().map { 5 }.run())
let done: Result<Void, Never> = .success(())
print(done.map { "done" })
print(Int?.parse("7")!!, [Int?.parse("x") == nil])
