// expect-error: 5:6: escaped newline at the last line is not allowed
// There is no next line to join.
let s = """
    a
    b\
    """
print(s)
