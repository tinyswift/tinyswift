// Many short-lived objects: freed memory is reused, and the heap grows
// when a long list needs more than the initial memory.

final class Cell {
    var value: Int
    var next: Cell?
    init(_ value: Int, _ next: Cell?) {
        self.value = value
        self.next = next
    }
}

func build(_ n: Int) -> Cell? {
    var head: Cell? = nil
    for i in 0..<n {
        head = Cell(i, head)
    }
    return head
}

func total(_ list: Cell?) -> Int {
    var sum = 0
    var cur = list
    while let c = cur {
        sum += c.value
        cur = c.next
    }
    return sum
}

var grand = 0
for round in 0..<40 {
    grand += total(build(300 + round))
}
print(grand)

// A list too long for the first 64 KiB of heap.
let long = build(5000)
print(total(long))
