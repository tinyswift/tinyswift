var xs = [1, 2, 3, 4, 5, 6]
xs.removeFirst(2)
print(xs)
xs.removeLast(3)
print(xs)
xs.removeFirst(0)
let first = xs.removeFirst()
print(first, xs)
struct Q {
    var items: [String] = ["a", "b", "c"]
}
var q = Q()
q.items.removeFirst(1)
print(q.items)
