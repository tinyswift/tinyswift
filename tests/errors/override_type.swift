class A {
    var size: Int { 1 }
}
class B: A {
    override var size: String { "big" }
}
// expect-error: 5:18: property 'size' with type 'String' cannot override a property with type 'Int'
