// Labels may be missing, and a function that throws nothing may be called
// as one that throws.
func loose() {
    let named: Any = (x: 1, y: 2)
    let plain: Any = (3, 4)
    print((named as? (Int, Int)) ?? (0, 0), (plain as? (x: Int, y: Int))?.x ?? 0)
    print(named is (x: Int, y: Int), named is (a: Int, b: Int))
    let sure: Any = { () -> Int in 5 }
    if let f = sure as? () throws -> Int {
        print((try? f()) ?? 0)
    }
}

loose()
