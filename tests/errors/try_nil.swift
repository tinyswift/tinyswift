// expect-error: 6:17: 'nil' requires a contextual type
func half(_ n: Int) throws -> Int {
    return n / 2
}

let some = try? nil
print(some ?? 0, try? half(4))
