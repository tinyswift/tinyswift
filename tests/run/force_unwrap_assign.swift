// Assigning through a force unwrap changes the value in place.
struct Point {
    var x = 0
    var tags: [String] = []
}
final class Counter {
    var n = 0
}

var points: [String: Point] = ["a": Point()]
points["a"]!.x = 3
points["a"]!.x += 4
points["a"]!.tags += ["t"]
print(points["a"]!.x, points["a"]!.tags)

var maybe: Point? = Point()
maybe!.x = 9
print(maybe!.x)

var counts: [String: Int] = ["k": 1]
counts["k"]! += 41
counts["k"]! = counts["k"]! * 2
print(counts["k"]!)

let counter: Counter? = Counter()
counter!.n = 5
print(counter!.n)

var slots: [Point?] = [Point(), nil]
slots[0]!.x = 2
print(slots[0]!.x, slots[1] == nil)

var grid: [Int]? = [1, 2]
grid![1] = 20
print(grid!)
