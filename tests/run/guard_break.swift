// A 'break' in a guard's else must not release what the guard binds
// (it holds the previous iteration's value there).

var items: [Character] = []
for ch in "hey" {
    items.append(ch)
}
var i = 0
func next() -> Character? {
    if i == items.count {
        return nil
    }
    i += 1
    return items[i - 1]
}
func drain() {
    while true {
        guard let ch = next() else {
            break
        }
        print(ch)
    }
}
drain()
