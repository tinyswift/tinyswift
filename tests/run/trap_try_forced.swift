// expect-trap: 'try!' expression unexpectedly raised an error
struct Oops: Error {}
func fail(_ n: Int) throws -> Int {
    if n > 1 {
        throw Oops()
    }
    return n
}
print(try! fail(1))
print(try! fail(2))
