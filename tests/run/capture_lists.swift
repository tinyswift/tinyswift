var x = 1
let f = { [x] in print("captured", x) }
let g = { print("live", x) }
x = 2
f()
g()
var counter = 10
let add = { [counter] (n: Int) -> Int in counter + n }
counter = 100
print(add(1))
let fs = [0, 1, 2].map { (i: Int) -> () -> Int in
    let f = { [i] in i * 10 }
    return f
}
print(fs.map { $0() })
var name = "a"
let greet = { [name, upper = name.uppercased()] in print(name, upper) }
name = "b"
greet()
func apply(_ h: (Int) -> Int) -> Int { h(5) }
var k = 3
print(apply { [k] v in v * k })
class Box {
    var v = 7
    func make() -> () -> Int {
        return { [self] in v + 1 }
    }
}
print(Box().make()())
var items = [1, 2]
let snap = { [items] in items.count }
items.append(3)
print(snap(), items.count)
