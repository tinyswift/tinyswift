enum Dir: String {
    case up, down = "D"
}
enum Num: Int {
    case one = 1, two
}
struct T: RawRepresentable {
    var rawValue: String
}
struct U: RawRepresentable, Hashable {
    let rawValue: Int
    init?(rawValue: Int) { if rawValue < 0 { return nil
        }
        self.rawValue = rawValue }
}
func show<R: RawRepresentable>(_ r: R) where R.RawValue == String {
    print(r.rawValue)
}
func make<R: RawRepresentable>(_ t: R.Type, _ v: R.RawValue) -> R? {
    return R(rawValue: v)
}
show(Dir.down)
show(T(rawValue: "t"))
print(make(Num.self, 2)!, make(Num.self, 9) == nil, make(U.self, -1) == nil, make(U.self, 4)!.rawValue)
extension RawRepresentable where RawValue == Int {
    var twice: Int { rawValue * 2 }
}
print(Num.two.twice, U(rawValue: 5)!.twice)
