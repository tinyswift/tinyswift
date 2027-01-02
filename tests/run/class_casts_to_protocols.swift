// Casts of an object to a protocol that only subclasses of its type
// conform to.
protocol Drawable {
    func draw() -> String
}

protocol Named: AnyObject {
    var name: String { get set }
}

class View {
    var id = 1
}

class Label: View, Drawable {
    func draw() -> String { "label \(id)" }
}

final class BigLabel: Label, Named {
    var name = "big"
    override func draw() -> String { "BIG \(id)" }
}

final class Image: View, Drawable, Named {
    var name = "image"
    func draw() -> String { "image \(name)" }
}

final class Box<T>: View, Drawable {
    let value: T
    init(_ value: T) { self.value = value }
    func draw() -> String { "box \(value)" }
}

let views: [View] = [View(), Label(), BigLabel(), Image(), Box(5), Box("x")]
for (k, v) in views.enumerated() {
    v.id = k
    if let d = v as? any Drawable {
        print(d.draw(), terminator: " ")
    }
    if let n = v as? any Named {
        n.name += "!"
        print(n.name, terminator: " ")
    }
    if let both = v as? any Drawable & Named {
        print(both.draw(), both.name, terminator: " ")
    }
    print(v is any Drawable, v is any Named)
}
print(views.compactMap { $0 as? any Drawable }.map { $0.draw() })
print((views[3] as! any Named).name)
let maybe: View? = views[2]
print((maybe as? any Drawable)?.draw() ?? "none")
