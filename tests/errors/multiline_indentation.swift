// expect-error: 5:3: insufficient indentation of line in multi-line string literal
// Every line starts with the indentation of the closing quotes.
let s = """
    a
  b
    """
print(s)
