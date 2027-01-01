// Protocols that only subclasses of a class conform to, and `any View & P`.
class Responder {
    var active = false
    func respond() -> String { "no" }
}

class View: Responder {
    var id: Int
    var tags: [String] = []
    init(_ id: Int) { self.id = id }
    func describe(_ prefix: String = "view") -> String { "\(prefix) \(id)" }
    subscript(i: Int) -> Int { id * i }
}

protocol Screen: View {
    var title: String { get set }
    func show() -> String
}

extension Screen {
    func both() -> String { "\(title): \(describe()) \(respond())" }
}

protocol Clickable: AnyObject {
    func click()
}

protocol Focusable where Self: Responder {
    var order: Int { get }
}

final class Menu: View, Screen, Clickable, Focusable {
    var title = "menu"
    let order = 3
    func show() -> String { "[\(title)]" }
    func click() { id += 1 }
    override func respond() -> String { "yes" }
}

class Panel: View, Clickable {
    func click() { id -= 1 }
}

let screen: any Screen = Menu(1)
print(screen.title, screen.id, screen.describe(), screen.describe("a"), screen.respond(), screen.both())
screen.id = 5
screen.tags.append("new")
screen.active.toggle()
print(screen.id, screen.tags, screen.active, screen.show())

let view: View = screen
print(view === screen, view.id)

func press(_ v: any View & Clickable) -> Int {
    v.click()
    return v.id
}
print(press(Menu(7)), press(Panel(7)))

func name<T: Screen>(_ t: T) -> String { "\(t.title) \(t.id) \(t.active)" }
print(name(Menu(2)))

struct Holder {
    weak var target: (View & Clickable)?
    var all: [View & Clickable] = []
}
let panel = Panel(9)
var holder = Holder(target: panel, all: [panel, Menu(4)])
holder.target?.click()
print(holder.target?.id ?? 0, holder.all.map { $0.describe() })
print(holder.all.map { $0.id }.reduce(0, +))

let things: [View] = [View(1), Menu(2), Panel(3)]
for t in things {
    if let c = t as? any View & Clickable {
        c.click()
        print(c.id, terminator: " ")
    }
    if let s = t as? any Screen { print(s.title, s.id, terminator: " ") }
    if t is any Focusable { print("focus", terminator: " ") }
}
print()
func take(_ r: Responder) -> String { r.respond() }
print(take(screen), take(holder.all[0]))
let f: any Focusable = Menu(1)
print(f.order, f.active, (f as? View)?.id ?? 0)
typealias Button = View & Clickable
func id(_ b: Button) -> Int { b.id }
print(id(panel))
