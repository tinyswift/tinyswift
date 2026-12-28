// Flips prefixes of every permutation of 10 numbers (fannkuch-redux).
func fannkuch(_ n: Int) -> (Int, Int) {
    var perm = [Int](repeating: 0, count: n)
    var perm1 = Array(0..<n)
    var count = [Int](repeating: 0, count: n)
    var maxFlips = 0
    var checksum = 0
    var r = n
    var even = true
    while true {
        while r != 1 {
            count[r - 1] = r
            r -= 1
        }
        for i in 0..<n {
            perm[i] = perm1[i]
        }
        var flips = 0
        while perm[0] != 0 {
            var lo = 0
            var hi = perm[0]
            while lo < hi {
                perm.swapAt(lo, hi)
                lo += 1
                hi -= 1
            }
            flips += 1
        }
        maxFlips = max(maxFlips, flips)
        checksum += even ? flips : -flips
        while true {
            if r == n {
                return (checksum, maxFlips)
            }
            let first = perm1[0]
            for i in 0..<r {
                perm1[i] = perm1[i + 1]
            }
            perm1[r] = first
            count[r] -= 1
            if count[r] > 0 {
                break
            }
            r += 1
        }
        even.toggle()
    }
}

let (checksum, maxFlips) = fannkuch(10)
print(checksum, maxFlips)
