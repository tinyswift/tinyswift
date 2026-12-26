// Modules whose public declarations show what is not public, each after a
// line with the error. Swift must reject them too.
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
// error: method 'f(_:)' must be declared public because it matches a requirement in public protocol 'P'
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
