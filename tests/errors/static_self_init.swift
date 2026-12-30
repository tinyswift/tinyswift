// expect-error: 7:21: constructing an object of class type 'Self' with a metatype value must use a 'required' initializer
func size<T>(_ type: T.Type) -> Int { return MemoryLayout<T>.size }
class C {
    init(i: Int) {}
    required init(d: Double) {}
    static func make() -> C {
        return self.init(i: size(Int.self))
    }
}
_ = C.make()
