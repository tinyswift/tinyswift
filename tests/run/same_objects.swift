// `===` with values of type `AnyObject?`.
final class C {}
func same(_ a: @autoclosure () throws -> AnyObject?, _ b: @autoclosure () throws -> AnyObject?) rethrows -> Bool {
    if try a() !== b() { return false }
    return true
}
func same2(_ a: AnyObject?, _ b: AnyObject?) -> Bool { a === b }
let c = C()
print(same(c, c), same(c, C()))
print(same2(c, nil), same2(nil, nil))
