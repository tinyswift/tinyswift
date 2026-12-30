// `Swift.` before the standard library's names, `copy`, and what the
// compiler reads past.
struct E: Swift.Error { let e: Swift.Int }
func f(_ x: Swift.String) -> Swift.Array<Swift.Int> {
    Swift.print(x)
    return [Swift.max(1, 2)]
}
print(f("a"))
let r: Swift.Result<Int, E> = .success(1)
print(r)

let a = [1, 2]
let b = copy a
func g(_ x: borrowing [Int]) -> [Int] { copy x }
struct S {
    var v = [1]
    nonmutating func me() -> S { copy self }
}
print(b, g(a), S().me().v)

#if false
#error("not here")
#endif
@_disfavoredOverload func h() -> Int { 4 }
print(h())
