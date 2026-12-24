struct Point {
    var x = 0
}
let p = Point()
// expect-error: 6:17: 'weak' may only be applied to class and class-bound protocol types, not 'Point'
let f = { [weak p] in print(p.x) }
f()
