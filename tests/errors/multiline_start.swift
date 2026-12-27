// expect-error: 3:12: multi-line string literal content must begin on a new line
// The text starts on the line after the opening quotes.
let s = """a
    """
print(s)
