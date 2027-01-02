// Collection literals whose values have nothing in common but `Any`, as
// parts of other expressions.
func show(_ x: Any) -> String { "\(x)" }

print([1, "a", 2.5])
print([1, nil, "b"].count, [true, "x"].count)

let d: [String: Any] = [
    "x": ["a": 1, "b": "c"], "y": [1, "z"], "e": [] as [Int], "n": ["k": ["v": 1, "w": [true, "q"]]],
]
let x = d["x"] as! [String: Any]
print(x["a"]!, x["b"]!, (d["y"] as! [Any]).count, (d["e"] as! [Int]).count)
let n = d["n"] as! [String: [String: Any]]
print((n["k"]!["w"] as! [Any])[1], n["k"]!["v"] as! Int)

let a: [Any] = [1, [2, "x"], ["k": 1, "l": "m"]]
print(a.count, a[0], a[1], (a[2] as! [String: Any])["l"] as! String)
print(show([1, "b"]), show(["k": 1]))

// What is wanted says what the result of the subscript is.
@dynamicMemberLookup
struct Config {
    private var values: [String: Any]
    init(_ values: [String: Any]) { self.values = values }
    subscript<T>(dynamicMember name: String) -> T? { values[name] as? T }
}

let c = Config(["port": 80, "host": "h", "db": ["user": "u", "size": 3]])
let port: Int? = c.port
let host: String? = c.host
let wrong: Int? = c.host
print(port!, host!, wrong == nil)
func need(_ x: Int?) -> Int { x ?? -1 }
print(need(c.port), need(c.other))
if let db: [String: Any] = c.db { print(db["size"]!) }
