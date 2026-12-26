import Json
import Xml

struct Entry {
    var json: Json.Value
    var xml: Xml.Value
}

func helper(_ n: Int) -> Int {
    return n * 2
}

class Fancy: Xml.Reader {
    let depth = 1
}

struct Mine: Json.Node {
    func render() -> String {
        return "mine"
    }
}

extension Json.Value {
    func twice() -> String {
        return render() + render()
    }
}

let depth = 100
let e = Entry(json: Json.parse("12"), xml: Xml.parse("a"))
print(e.json.render(), e.xml.render(), helper(4), depth)
print(e)
print(Json.maxDepth(), Xml.maxDepth())
print(describe(e.json), describe(e.xml))
print("in text: \(Json.parse("x").twice())")
var s = Json.Stack<Json.Value>()
s.push(.number(1))
s.push(Json.Value.text("t"))
print(s.size, total(), s)
let nodes: [any Json.Node] = [Mine(), Json.Value.number(3)]
for n in nodes {
    print(n.render())
}
let p = Json.Value.Path(parts: ["a", "b"])
print(p.joined(), p)
print(Fancy().depth, Json.Reader().level())
print(jsonRoot(), xmlRoot(), wrap(3))
print(Json.Duration(ticks: 3))
let f: (String) -> Xml.Value = Xml.parse
print(f("fn"))
if let v = nodes[1] as? Json.Value {
    print("cast", v)
}
print(pause())

// Functions of several modules are overloads; the module's own hide those
// with the same types.
func same(_ x: Int) -> String {
    return "own same"
}

func zip(_ x: Int) -> Int {
    return x
}

print(generic(1), generic("x", times: 2), same(1), Json.same(1))
for (a, b) in zip([zip(1), zip(2)], ["a", "b"]) {
    print(a, b)
}
let id: Json.Id = 4
let key: Xml.Id = "k"
print(id, key)

// Locals and members hide top-level names.
func locals(_ total: String) -> String {
    let wrap = { (parse: Int) -> Int in parse + 1 }
    func maxDepth(_ n: Int) -> Int {
        return n
    }
    return total + "\(wrap(1)) \(maxDepth(3))"
}

print(locals("t"), App.depth, App.locals("q"))
