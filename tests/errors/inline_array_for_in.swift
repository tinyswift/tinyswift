// expect-error: 3:10: for-in loop requires 'InlineArray<2, Int>' to conform to 'Sequence'
let a: InlineArray<2, Int> = [1, 2]
for x in a {
    print(x)
}
