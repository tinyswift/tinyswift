// expect-error: 3:9: expression is 'async' but is not marked with 'await'
func pause() async throws {
    try Task.sleep(nanoseconds: 10)
}
