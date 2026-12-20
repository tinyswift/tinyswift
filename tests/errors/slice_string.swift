let s = "abc"
print(String(s[0..<1]))
// expect-error: 2:14: 'subscript(_:)' is unavailable: cannot subscript String with an integer range, use a String.Index range instead
