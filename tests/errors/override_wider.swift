class A { func p() -> B { B() } }
class B: A { override func p() -> A { self } }
// expect-error: 2:28: method does not override any method from its superclass
