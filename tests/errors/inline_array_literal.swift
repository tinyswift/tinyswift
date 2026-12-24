// expect-error: 2:30: expected 3 elements in inline array literal, but got 2
let a: InlineArray<3, Int> = [1, 2]
print(a.count)
