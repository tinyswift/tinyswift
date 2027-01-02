// A task group given on to functions that add tasks.
func add(_ n: Int, to group: inout TaskGroup<Int>) {
    group.addTask { n * n }
}

let sum = await withTaskGroup(of: Int.self) { group in
    var left = [1, 2, 3, 4, 5]
    func next(_ group: inout TaskGroup<Int>) {
        if let n = left.popLast() {
            add(n, to: &group)
        }
    }
    next(&group)
    next(&group)
    var sum = 0
    while let square = await group.next() {
        sum += square
        next(&group)
    }
    return sum
}
print(sum)
