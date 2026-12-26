// Tail recursion 3,000,000 calls deep: WebAssembly tail calls
// (`return_call`) run it in constant stack space.
func count(_ n: Int, _ acc: Int) -> Int {
    if n == 0 {
        return acc
    }
    return count(n - 1, acc + n % 7)
}
print(count(3_000_000, 0))
