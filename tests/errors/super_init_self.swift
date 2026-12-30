class A { var n: String; init() { n = Self.tag() }; class func tag() -> String { "a" } }
class B: A { var k = 1; init(k: Int) { self.k = k; super.init() }; override class func tag() -> String { "b" } }
print(B(k: 1).n)
// expect-error: 2:58: calling 'init' of the superclass, which depends on 'Self', is not supported yet
