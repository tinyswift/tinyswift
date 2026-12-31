protocol A {}
protocol B: A { init() }
struct S: B {}
struct R: A {}
func createB<T: B>(_: T.Type) -> T { T.init() }
func takesA<T: A>(_ type: T.Type) -> T? {
    if let b = T.self as? B.Type {
        return createB(b) as? T
    }
    return nil
}
print(takesA(S.self) != nil, takesA(R.self) == nil)
func h<T>(_ x: any A, _: T.Type) -> T? { x as? T }
print(h(S(), S.self) != nil, h(S(), Int.self) == nil, h(S(), String.self) as Any)
func i<T>(_ x: any A, _: T.Type) -> Bool { x is T }
print(i(S(), S.self), i(S(), Int.self), i(R(), S.self))
