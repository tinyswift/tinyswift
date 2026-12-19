// expect-error: 5:10: for-in loop requires 'P' to conform to 'Sequence'
struct P {
    var x: Int
}
for v in P(x: 1) {
    print(v)
}
