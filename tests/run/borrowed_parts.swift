// Arguments that are parts of a variable which the same call changes.
struct Box {
    var name: String
    var items: [String]
    var pair: (String, Int)
}
func rename(_ old: String, _ box: inout Box) {
    box.name = "new " + box.name
    box.items = [box.name]
    box.pair = (box.name + "!", 2)
    print(old, box.name)
}
func clear(_ old: [String], _ box: inout Box) {
    box.items = []
    box.name = ""
    print(old, box.items.count)
}
func twice(_ a: String, _ change: () -> Void) {
    change()
    print(a)
}
func run(_ n: Int) {
    var box = Box(name: "box \(n)", items: ["a\(n)", "b"], pair: ("p\(n)", 1))
    rename(box.name, &box)
    rename(box.pair.0, &box)
    clear(box.items, &box)
    box.name = "left \(n)"
    twice(box.name) { box.name = "right \(n)" }
    let fixed = box
    twice(fixed.name) { box = Box(name: "", items: [], pair: ("", 0)) }
    print(box.name.isEmpty, fixed.name)
}
run(1)
run(2)
