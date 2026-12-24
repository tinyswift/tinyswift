let (a, b): (Int, String) = (1, "x")
print(a, b)
let (w, h): (Double, Double) = (3, 4)
print(w * h)
var (lo, hi): (Int, Int?) = (1, nil)
hi = lo + 1
lo += 10
print(lo, hi ?? 0)
func bounds(_ xs: [Int]) -> (Int, Int) {
    return (xs.min() ?? 0, xs.max() ?? 0)
}
let (first, _): (Int, Int) = bounds([4, 2, 9])
print(first)
