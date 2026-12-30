class A { var p: A { get { self } set {} } }
class B: A { override var p: B { get { self } set {} } }
// expect-error: 2:27: property 'p' with type 'B' cannot override a property with type 'A'
