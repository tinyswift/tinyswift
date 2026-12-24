// expect-error: 11:13: cannot partially consume 'd' when it has a deinitializer
enum Door: ~Copyable {
    case open(Int)
    case shut

    deinit { print("gone") }
}

func f() {
    let d = Door.open(1)
    if case .open(let n) = d {
        print(n)
    }
}
