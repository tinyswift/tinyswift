// Lazy properties whose type follows from what the program declares.
func seconds(_ n: Int) -> Double { Double(n) }
final class L {
    let name: String
    var width: Double = 2
    init(name: String) { self.name = name }
    lazy var title = "x" + name
    lazy var area = 2 * width
    lazy var same = name
    lazy var big = self.width > 1
    lazy var all = compute()
    lazy var time = seconds(4)
    lazy var three = { 3 }()
    lazy var list = { () -> [Int] in [1, 2] }()
    lazy var built = {
        var parts: [String] = []
        parts.append(self.name)
        parts.append("z")
        return parts
    }()
    lazy var made = {
        let n = Note()
        n.text = "q"
        return n
    }()
    lazy var which = big ? "big" : "small"
    func compute() -> [String: Int] { print("computed"); return ["a": 1] }
}
final class Note { var text = "" }
let l = L(name: "n")
print(l.title, l.area, l.same, l.big, l.all, l.time, l.three, l.list, l.built, l.made.text)
l.all["b"] = 2
print(l.all.count)
struct Sc { lazy var all = compute(); func compute() -> [String] { ["q"] } }
var sc = Sc(); print(sc.all)
