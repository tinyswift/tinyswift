// expect-error: 5:6: multi-line string literal closing delimiter must begin on a new line
// The closing quotes have a line of their own.
let s = """
    a
    b"""
print(s)
