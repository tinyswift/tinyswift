// Pointers stored in memory: pointers to pointers and pointer fields.
struct Node {
    var value: Int
    var next: UnsafeMutablePointer<Int>
}

let cells = UnsafeMutablePointer<Int>.allocate(capacity: 3)
cells.initialize(repeating: 0, count: 3)
let table = UnsafeMutablePointer<UnsafeMutablePointer<Int>>.allocate(capacity: 3)
for i in 0..<3 {
    table[i] = cells + i
    table[i].pointee = (i + 1) * 10
}
print(table[0].pointee, table[2].pointee, cells[1])
table[1] = table[2]
table[1].pointee += 1
print(cells[2])

let node = UnsafeMutablePointer<Node>.allocate(capacity: 1)
node.pointee = Node(value: 7, next: cells)
node.pointee.next[1] = 99
print(node.pointee.value, cells[1], node.pointee.next == cells)

let grid = UnsafeMutablePointer<UnsafeMutablePointer<UnsafeMutablePointer<Int>>>.allocate(capacity: 1)
grid.pointee = table
print(grid.pointee[0].pointee)
grid.deallocate()
node.deallocate()
table.deallocate()
cells.deallocate()
