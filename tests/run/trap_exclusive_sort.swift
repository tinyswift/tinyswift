// expect-trap: Fatal error: overlapping accesses to 'List.items', but modification requires exclusive access
final class List {
    var items = [3, 1, 2]

    func sort(_ watch: Bool) {
        items.sort { a, b in
            if watch {
                print("sorting", self.items.count)
            }
            return a < b
        }
    }
}

let list = List()
list.sort(false)
print(list.items)
list.sort(true)
