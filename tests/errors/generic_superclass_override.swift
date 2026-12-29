class A<T> { func f(_ x: T) {} }
class B: A<Int> { override func f(_ x: String) {} }
// expect-error: 2:33: method does not override any method from its superclass
