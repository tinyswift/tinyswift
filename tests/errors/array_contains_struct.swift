struct P {
    var x: Int
}
let ps = [P(x: 1)]
print(ps.contains(P(x: 1)))
// expect-error: 5:10: referencing instance method 'contains' on 'Array' requires that 'P' conform to 'Equatable'
