// C's clocks, for the programs that name one.
func time(_ to: UnsafeMutablePointer<Int>?) -> Int {
    let now = Int(Date().timeIntervalSince1970)
    to?.pointee = now
    return now
}
var CLOCKS_PER_SEC: Int { 1_000_000 }
func difftime(_ end: Int, _ start: Int) -> Double { Double(end - start) }
