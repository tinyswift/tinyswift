// What extensions of public protocols give public types.
public protocol P1 {
    associatedtype A = Void
    func makeA() -> A
}
extension P1 where A == Void {
    public func makeA() -> A { fatalError() }
}
public struct S2 {}
public struct S3 {}
extension S2: P1 {
    public typealias A = S3
}
public protocol P3: P1 where A == S3 {}
extension P3 {
    public func makeA() -> A { fatalError() }
}
extension S2: P3 {}
print("ok")
