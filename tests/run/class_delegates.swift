// Classes: inheritance, weak references, protocols with defaults, deinit order.
protocol Delegate: AnyObject { func changed(_ v: View, from old: Int) }
extension Delegate { func changed(_ v: View, from old: Int) { print("default", old) } }
class View: Equatable, Hashable { var tag = 0 { willSet { print("will", newValue) } didSet { if tag != oldValue { delegate?.changed(self, from: oldValue) } } }
    weak var delegate: Delegate?; private(set) lazy var id: String = { "view-\(tag)" }(); unowned let owner: Owner
    required init(owner: Owner) { self.owner = owner }
    func draw() -> String { "\(type(of: self))(\(tag))" }
    static func == (a: View, b: View) -> Bool { a === b }; func hash(into h: inout Hasher) { h.combine(ObjectIdentifier(self)) }
    class var kind: String { "view" } }
final class Button: View { var title: String; convenience init(_ t: String, owner: Owner) { self.init(owner: owner); title = t }
    required init(owner: Owner) { title = "?"; super.init(owner: owner) }
    override func draw() -> String { "[" + title + "]" + super.draw() }; override class var kind: String { "button" }
    override var tag: Int { didSet { print("button did", oldValue, tag) } } }
final class Owner: Delegate { var views: [View] = []; let name: String; init(_ n: String) { name = n }
    func changed(_ v: View, from old: Int) { print(name, v.draw(), "was", old) }; deinit { print("bye", name, views.count) } }
do { let o = Owner("main"); let b = Button("OK", owner: o); b.delegate = o; b.tag = 3; b.tag = 3; o.views = [b, View(owner: o)]
    print(o.views.map { $0.draw() }, b.id, b.owner.name, Set([b, b]).count, o.views.firstIndex(of: b)!)
    let types: [View.Type] = [View.self, Button.self]; print(types.map { $0.kind }, types[1].init(owner: o).draw(), o.views.compactMap { $0 as? Button }.count)
    if let v = o.views.first(where: { $0 is Button }), let title = (v as? Button)?.title { print(title) } }
class Animal { func speak() -> String { "..." } }; class Dog: Animal { override func speak() -> String { "Woof" } }
func loudest<A: Animal>(_ xs: [A], by f: (A) -> Int) -> A? { xs.max { f($0) < f($1) } }
print(loudest([Dog(), Animal()]) { $0.speak().count }?.speak() ?? "-")
