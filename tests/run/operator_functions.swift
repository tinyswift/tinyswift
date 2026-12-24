let xs = [3, 1, 2]
print(xs.reduce(0, +), xs.reduce(1, *), xs.sorted(by: >), xs.sorted(by: <))
print(["pear", "fig"].sorted(by: <), ["a", "b"].reduce("", +))
func check(_ a: Int, _ b: Int, _ test: (Int, Int) -> Bool) -> Bool {
    return test(a, b)
}
print(check(1, 2, <), check(1, 2, ==), check(2, 2, >=))
print([true, true].reduce(true, &&), [false, true].reduce(false, ||))
