var s = "abc"
s.count = 2
// expect-error: 2:3: cannot assign to property: 'count' is a get-only property
