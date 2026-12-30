// `KeyValuePairs`.
let k: KeyValuePairs<String, Int> = ["b": 1, "a": 2, "b": 3]
print(k, k.count, k[1].key, k.first!.value)
for (a, b) in k { print(a, b) }
print(k.map { $0.key }, k.firstIndex(where: { $0.value == 2 })!)
let e: KeyValuePairs<Int, Bool> = [:]
print(e)
func f(_ x: KeyValuePairs<String, Any>) { print(x.count) }
f(["x": 1, "y": "z"])
