// expect-error: 17:20: value of type 'Int' has no member 'twice'
struct Job<T> {
    let run: (T) -> Void

    init(_ run: @escaping (T) -> Void) {
        self.run = run
    }

    init(_ make: @escaping () -> T?, done: Bool = true) {
        self.run = { _ in }
    }
}

let fine = Job<Int> { n in print(n) }
fine.run(1)
let job = Job<Int> { n in
    print(n + 1, n.twice())
}
