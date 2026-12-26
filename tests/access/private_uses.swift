// Programs that use what tests/access/private/store.swift keeps to itself,
// each a main.swift of that module, after a line with (the start of) the
// error. Swift must reject them too.
// ---
// error: 'limit' is inaccessible due to 'private' protection level
print(limit)
// ---
// error: 'describe' is inaccessible due to 'private' protection level
print(describe(1))
// ---
// error: 'Entry' is inaccessible due to 'private' protection level
let e: Entry? = nil
// ---
// error: 'Entry' is inaccessible due to 'private' protection level
print(Entry(key: "x"))
// ---
// error: 'Quiet' is inaccessible due to 'private' protection level
struct Mine: Quiet {}
// ---
// error: cannot assign to value: 'stored' setter is inaccessible
stored = 3
// ---
// error: 'entries' is inaccessible due to 'private' protection level
print(Store().entries.count)
// ---
// error: 'secret' is inaccessible due to 'fileprivate' protection level
print(Store().secret)
// ---
// error: 'step' is inaccessible due to 'private' protection level
print(Store.step)
// ---
// error: 'state' is inaccessible due to 'private' protection level
print(Store().state)
// ---
// error: 'State' is inaccessible due to 'fileprivate' protection level
print(Store.State.empty)
// ---
// error: 'listed' is inaccessible due to 'private' protection level
print(Store().listed())
// ---
// error: 'listed' is inaccessible due to 'private' protection level
extension Store {
    func all() -> String {
        return listed()
    }
}
// ---
// error: 'entries' is inaccessible due to 'private' protection level
extension Store {
    var count: Int {
        return entries.count
    }
}
// ---
// error: 'subscript' is inaccessible due to 'private' protection level
print(Store()[0])
// ---
// error: 'Store' initializer is inaccessible due to 'private' protection level
print(Store(quiet: true).misses)
// ---
// error: 'Sealed' initializer is inaccessible due to 'private' protection level
print(Sealed(code: 1).doubled)
// ---
// error: 'Lines' initializer is inaccessible due to 'fileprivate' protection level
print(Lines(count: 1).width)
// ---
// error: cannot assign to property: 'misses' setter is inaccessible
var s = Store()
s.misses = 3
// ---
// error: cannot use mutating member on immutable value: 'log' setter is inaccessible
var s = Store()
s.log.append("x")
// ---
// error: cannot pass immutable value as inout argument: 'misses' setter is inaccessible
func bump(_ n: inout Int) {
    n += 1
}
var s = Store()
bump(&s.misses)
// ---
// error: cannot assign to property: 'name' setter is inaccessible
let a = Animal()
a.name = "b"
// ---
// error: 'whisper' is inaccessible due to 'fileprivate' protection level
print(Token(name: "a", id: 1).whisper())
// ---
// error: 'loud' is inaccessible due to 'private' protection level
print(Token(name: "a", id: 1).loud())
// ---
// error: method does not override any method from its superclass
class Dog: Animal {
    override func noise() -> String {
        return "woof"
    }
}
// ---
// error: 'fed' is inaccessible due to 'private' protection level
class Dog: Animal {
    func hungry() -> Bool {
        return fed == 0
    }
}
// ---
// error: 'Box' initializer is inaccessible due to 'private' protection level
print(Box(1).label)
// ---
// error: 'subscript' is inaccessible due to 'private' protection level
extension Token {
    func third() -> String {
        return self[3]
    }
}
// ---
// error: 'subscript' is inaccessible due to 'private' protection level
class Crate: Box {
    subscript(i: Int) -> String {
        return "crate"
    }
}
print(Box()[1])
// ---
// error: 'Box' initializer is inaccessible due to 'private' protection level
// swift: argument passed to call that takes no arguments
class Crate: Box {
    init(_ n: Int) {
        super.init(n)
    }
}
