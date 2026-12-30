// A weak reference to an object that is made while its deinitializer runs is
// nil afterwards.
final class Watcher {
    weak var it: Item?
}

final class Item {
    let id: Int
    let watcher: Watcher
    weak var early: Watcher?
    init(_ id: Int, _ watcher: Watcher) {
        self.id = id
        self.watcher = watcher
        early = watcher
    }
    deinit {
        print("end", id, watcher.it == nil, early != nil)
        watcher.it = self
        print(watcher.it == nil)
    }
}

let w = Watcher()
func use(_ n: Int) {
    let i = Item(n, w)
    w.it = i
    print(w.it?.id ?? -1)
}
use(1)
print(w.it == nil)
use(2)
use(3)
print(w.it?.id ?? -1)
