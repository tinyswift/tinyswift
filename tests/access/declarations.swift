// Modules that are errors by themselves: declarations that show what others
// cannot see, and uses of what is private to a type. Each comes after a
// line with (the start of) the error. Swift must reject them too.
// ---
// error: function cannot be declared public because its parameter uses an internal type
struct Hidden {}
public func f(_ x: Hidden) {}
// ---
// error: function cannot be declared public because its result uses an internal type
struct Hidden {}
public func f() -> [Hidden?] {
    return []
}
// ---
// error: method cannot be declared public because its parameter uses an internal type
enum Hidden {
    case a
}
public struct S {
    public func f(_ x: (Int, Hidden)) {}
}
// ---
// error: initializer cannot be declared public because its parameter uses an internal type
struct Hidden {}
public struct S {
    public init(_ x: (Hidden) -> Void) {}
}
// ---
// error: property cannot be declared public because its type uses an internal type
struct Hidden {}
public struct S {
    public var x: Hidden?
}
// ---
// error: property cannot be declared public because its type uses an internal type
public struct S {
    struct Hidden {}
    public var x: Hidden {
        return Hidden()
    }
}
// ---
// error: property cannot be declared public because its type 'Hidden' uses an internal type
struct Hidden {}
public struct S {
    public var x = Hidden()
}
// ---
// error: constant cannot be declared public because its type uses a private type
private struct Hidden {}
public let x: Hidden = Hidden()
// ---
// error: type alias cannot be declared public because its underlying type uses an internal type
struct Hidden {}
public typealias Shown = Hidden
// ---
// error: enum case in a public enum uses an internal type
struct Hidden {}
public enum E {
    case a(Hidden)
}
// ---
// error: class cannot be declared public because its superclass is internal
class Hidden {}
public class C: Hidden {}
// ---
// error: superclass 'Closed' of open class must be open
public class Closed {}
open class C: Closed {}
// ---
// error: public protocol cannot refine an internal protocol
protocol Hidden {}
public protocol P: Hidden {}
// ---
// error: generic function cannot be declared public because its generic parameter uses an internal type
protocol Hidden {}
public func f<T: Hidden>(_ x: T) {}
// ---
// error: generic struct cannot be declared public because its generic parameter uses an internal type
protocol Hidden {}
public struct S<T: Hidden> {
    let x: T
}
// ---
// error: method 'f' must be declared public because it matches a requirement in public protocol 'P'
public protocol P {
    func f(_ x: Int)
}
public struct S: P {
    func f(_ x: Int) {}
}
// ---
// error: property 'x' must be declared public because it matches a requirement in public protocol 'P'
public protocol P {
    var x: Int { get }
}
public struct S: P {
    let x = 1
}
// ---
// error: initializer 'init(x:)' must be declared public because it matches a requirement in public protocol 'P'
public protocol P {
    init(x: Int)
}
public struct S: P {
    init(x: Int) {}
}
// ---
// error: property 'description' must be declared public because it matches a requirement in public protocol 'CustomStringConvertible'
public struct S: CustomStringConvertible {
    var description: String {
        return "S"
    }
}
// ---
// error: method '==' must be declared public because it matches a requirement in public protocol 'Equatable'
public struct S: Equatable {
    static func == (a: S, b: S) -> Bool {
        return true
    }
}
// ---
// error: 'bar' is inaccessible due to 'private' protection level
struct S {
    private var bar = 1
}
func f(_ s: S) -> Int {
    return s.bar
}
// ---
// error: 'foo' is inaccessible due to 'private' protection level
class Base {
    private func foo() {}
}
class Sub: Base {
    func test() {
        foo()
    }
}
// ---
// error: 'Inner' is inaccessible due to 'private' protection level
struct S {
    private struct Inner {}
}
func f() {
    _ = S.Inner()
}
// ---
// error: 'Inner' is inaccessible due to 'private' protection level
struct S {
    private struct Inner {}
}
struct T {
    private var x: S.Inner?
}
// ---
// error: 'S' initializer is inaccessible due to 'private' protection level
struct S {
    private var x: Int
}
func f() -> S {
    return S(x: 1)
}
// ---
// error: 'n' is inaccessible due to 'private' protection level
struct S {
    struct Inner {
        private var n = 1
    }
    func f(_ x: Inner) -> Int {
        return x.n
    }
}
// ---
// error: function must be declared private or fileprivate because its parameter uses a private type
private struct Hidden {}
func f(_ x: Hidden) {}
// ---
// error: function cannot be declared internal because its result uses a fileprivate type
fileprivate struct Hidden {}
internal func f() -> Hidden {
    return Hidden()
}
// ---
// error: property must be declared fileprivate because its type uses a private type
private struct Hidden {}
struct S {
    var x: Hidden?
}
// ---
// error: property must be declared private because its type uses a private type
struct S {
    private struct Inner {}
    var x: Inner?
}
// ---
// error: property cannot be declared fileprivate because its type uses a private type
struct S {
    private struct Inner {}
    fileprivate var x: Inner?
}
// ---
// error: property must be declared fileprivate because its type 'Hidden' uses a private type
private struct Hidden {}
struct S {
    let x = Hidden()
}
// ---
// error: method must be declared fileprivate because its parameter uses a private type
private struct Hidden {}
struct S {
    func f(_ x: [Hidden]) {}
}
// ---
// error: method must be declared private because its result uses a private type
struct S {
    private struct Inner {}
}
extension S {
    func f() -> Inner {
        return Inner()
    }
}
// ---
// error: subscript must be declared fileprivate because its element type uses a private type
private struct Hidden {}
struct S {
    subscript(i: Int) -> Hidden {
        return Hidden()
    }
}
// ---
// error: subscript must be declared fileprivate because its index uses a private type
private struct Hidden {}
struct S {
    subscript(i: Hidden) -> Int {
        return 1
    }
}
// ---
// error: initializer must be declared fileprivate because its parameter uses a private type
private struct Hidden {}
struct S {
    init(_ x: Hidden) {}
}
// ---
// error: variable must be declared private or fileprivate because its type uses a private type
private struct Hidden {}
var x: Hidden? = nil
// ---
// error: constant must be declared private or fileprivate because its type 'Hidden' uses a private type
private struct Hidden {}
let x = Hidden()
// ---
// error: type alias must be declared private or fileprivate because its underlying type uses a private type
private struct Hidden {}
typealias Shown = [Hidden]
// ---
// error: enum case in an internal enum uses a private type
private struct Hidden {}
enum E {
    case a(Hidden)
}
// ---
// error: class must be declared private or fileprivate because its superclass is private
private class Hidden {}
class C: Hidden {}
// ---
// error: protocol must be declared private or fileprivate because it refines a private protocol
private protocol Hidden {}
protocol P: Hidden {}
// ---
// error: generic function must be declared private or fileprivate because its generic parameter uses a private type
private protocol Hidden {}
func f<T: Hidden>(_ x: T) {}
// ---
// error: generic struct must be declared private or fileprivate because its generic parameter uses a private type
private protocol Hidden {}
struct S<T: Hidden> {
    let x: T
}
// ---
// error: method 'f' must be declared internal because it matches a requirement in internal protocol 'P'
protocol P {
    func f(_ x: Int)
}
struct S: P {
    private func f(_ x: Int) {}
}
// ---
// error: method 'f' must be declared fileprivate because it matches a requirement in private protocol 'P'
private protocol P {
    func f(_ x: Int)
}
struct S: P {
    private func f(_ x: Int) {}
}
// ---
// error: property 'x' must be as accessible as its enclosing type because it matches a requirement in protocol 'P'
protocol P {
    var x: Int { get }
}
private struct S: P {
    private let x = 1
}
// ---
// error: setter for property 'x' must be declared internal because it matches a requirement in internal protocol 'P'
protocol P {
    var x: Int { get set }
}
struct S: P {
    private(set) var x = 1
}
// ---
// error: property 'description' must be as accessible as its enclosing type because it matches a requirement in protocol 'CustomStringConvertible'
struct S: CustomStringConvertible {
    private var description: String {
        return "S"
    }
}
// ---
// error: overriding instance method must be as accessible as the declaration it overrides
class Base {
    func f() {}
}
class Sub: Base {
    fileprivate override func f() {}
}
// ---
// error: overriding instance method must be as accessible as its enclosing type
public class Base {
    public func f() {}
}
class Sub: Base {
    fileprivate override func f() {}
}
// ---
// error: invalid redeclaration of 'f
private func f(_ x: Int) {}
func f(_ x: Int) {}
