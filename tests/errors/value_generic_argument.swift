// expect-error: 5:20: cannot pass type 'Int' as a value for generic value 'size'
struct Ring<let size: Int> {
    var next = 0
}
func first(_ ring: Ring<Int>) -> Int { ring.next }
