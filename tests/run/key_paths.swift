// Key paths: as functions, as values, through `keyPath:` and written to.
struct Address { var city: String; var zip: [Int] }
struct Person { var name: String; let id: Int; var home: Address; var boss: Boss?
    var initial: Character { name.first! } }
final class Boss { var title: String; let rank = 3; init(_ t: String) { title = t } }
var ps = [
    Person(name: "Ann", id: 2, home: Address(city: "Oslo", zip: [1, 2]), boss: Boss("CEO")),
    Person(name: "Bo", id: 1, home: Address(city: "Rome", zip: []), boss: nil),
]
print(ps.map(\.name), ps.map(\.home.city), ps.map(\.initial))
print(ps.filter(\.home.zip.isEmpty).count, ps.map(\Person.name.count))
print(ps.compactMap(\.boss?.title), ps.map(\.self.id))
print([[1, 2], [3]].map(\.[0]), ["a", "bb"].map(\.count))
let name = \Person.name
print(ps[0][keyPath: name])
ps[0][keyPath: name] = "Zed"
ps[0][keyPath: name] += "!"
print(ps[0].name)
let id: KeyPath<Person, Int> = \.id
print(ps.map { $0[keyPath: id] })
let title = \Boss.title
let b = ps[0].boss!
b[keyPath: title] = "CTO"
print(b.title, b[keyPath: \.rank])
extension Array {
    func sorted<V: Comparable>(by path: KeyPath<Element, V>) -> [Element] {
        return sorted { $0[keyPath: path] < $1[keyPath: path] }
    }
}
print(ps.sorted(by: \.id).map(\.name))
func total<T>(_ xs: [T], _ path: KeyPath<T, Int>) -> Int { xs.reduce(0) { $0 + $1[keyPath: path] } }
print(total(ps, \.id), total(["abc", "d"], \.count))
struct Column<Row> { let title: String; let path: KeyPath<Row, String> }
let cols = [Column<Person>(title: "Name", path: \.name), Column<Person>(title: "City", path: \.home.city)]
for c in cols { print(c.title, ps.map { $0[keyPath: c.path] }) }
func update<T, V>(_ x: inout T, _ path: WritableKeyPath<T, V>, _ v: V) { x[keyPath: path] = v }
update(&ps[1], \.home.city, "Pisa")
update(&ps[1], \.home.zip, [5])
print(ps[1].home)
let f: (Person) -> String = \.name
print(f(ps[1]))
let zip0 = \Person.home.zip[0]
print(ps[1][keyPath: zip0])
