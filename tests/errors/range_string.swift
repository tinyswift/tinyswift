let first = "a"
// expect-error: 3:9: ranges of 'String' are not supported yet; only ranges of 'Int' are
let r = first..."z"
print(r)
