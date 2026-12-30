// Generic functions whose parameters are generic types with constraints.
protocol Named {
    var name: String { get }
}
struct Box<T: Named> {
    var item: T
    func swapped<U: Named>(_ other: Box<U>) -> (Box<U>, Box<T>) {
        return (other, self)
    }
}
struct Cat: Named {
    var name: String { return "cat" }
}
struct Dog: Named {
    var name: String { return "dog" }
}
typealias Crate<T: Named> = Box<T>
func label<T: Named>(_ b: Box<T>) -> String {
    return "a box with a \(b.item.name)"
}
func pack<T: Named>(_ x: T, in crates: inout [Crate<T>]) {
    crates.append(Box(item: x))
}
var crates: [Crate<Dog>] = []
pack(Dog(), in: &crates)
print(label(Box(item: Cat())), label(crates[0]))
let (a, b) = crates[0].swapped(Box(item: Cat()))
print(a.item.name, b.item.name)
