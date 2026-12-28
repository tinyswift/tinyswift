// Spans in a program whose closures capture `self` weakly.
final class Counter {
    var count = 0
    var onTick: (() -> Void)?
    var onRead: (() -> Int)?

    func start() {
        onTick = { [weak self] in
            guard let self = self else { return }
            self.count += [1, 2].span.count
        }
        onRead = { [unowned self] in
            return self.count
        }
    }
}

func first(_ xs: [Int]) -> Int {
    return xs.span[0]
}

func run() {
    let c = Counter()
    c.start()
    c.onTick?()
    print(c.count, c.onRead?() ?? -1, first([3]))
}
run()
