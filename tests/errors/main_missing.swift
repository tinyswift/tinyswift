struct A { static func main() {} }
@main struct B { func main() {} }
// expect-error: 2:14: 'B' is annotated with '@main' and must provide a main static function of type () -> Void, () throws -> Void, () async -> Void, or () async throws -> Void
