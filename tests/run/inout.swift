func increment(_ x: inout Int, by step: Int = 1) {
    x += step
}

func swapValues<T>(_ a: inout T, _ b: inout T) {
    let tmp = a
    a = b
    b = tmp
}

func appendTwice(_ list: inout [String], _ s: String) {
    list.append(s)
    list.append(s + "!")
}

struct Point {
    var x: Int
    var y: Int
    mutating func moveBy(_ dx: Int) { x += dx }
}

func nudge(_ p: inout Point) {
    p.moveBy(10)
    p.y -= 1
    increment(&p.x)
}

final class Counter {
    var value = 0
}

func reset(_ c: inout Counter) {
    c = Counter()
    c.value = 99
}

func bubbleSort(_ a: inout [Int]) {
    if a.count < 2 { return }
    for i in 0..<a.count {
        for j in 0..<(a.count - 1 - i) {
            if a[j] > a[j + 1] {
                let t = a[j]
                a[j] = a[j + 1]
                a[j + 1] = t
            }
        }
    }
}

func run() {
    var n = 5
    increment(&n)
    increment(&n, by: 10)
    print(n)

    var s1 = "left"
    var s2 = "right"
    swapValues(&s1, &s2)
    print(s1, s2)

    var words: [String] = []
    appendTwice(&words, "hi")
    appendTwice(&words, "yo")
    print(words)

    var p = Point(x: 1, y: 1)
    nudge(&p)
    print(p.x, p.y)

    var pts = [Point(x: 0, y: 0), Point(x: 5, y: 5)]
    nudge(&pts[1])
    print(pts[1].x, pts[1].y, pts[0].x)

    var c = Counter()
    let old = c
    reset(&c)
    print(c.value, old.value)

    var nums = [5, 3, 9, 1, 7]
    bubbleSort(&nums)
    print(nums)

    var copy = nums
    increment(&copy[0], by: 100)
    print(nums[0], copy[0])

    var grid = [[1, 2], [3, 4]]
    increment(&grid[1][0])
    print(grid)
}

run()
