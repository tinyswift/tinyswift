let a = [1, 2, 3]
let s = a[1...]
print(s)
// expect-error: 2:9: slices are only supported where a copy behaves the same
