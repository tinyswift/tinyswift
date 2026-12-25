// flags: --strict-memory-safety
// expect-error: 9:13: expression uses unsafe constructs but is not marked with 'unsafe'
@unsafe
func peek(_ address: Int) -> Int {
    return address
}

func caller() -> Int {
    let v = peek(16)
    return v
}
