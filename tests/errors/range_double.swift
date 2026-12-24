let scale = 1.5
// expect-error: 3:9: ranges of 'Double' are not supported yet; only ranges of 'Int' are
let r = scale..<2.0
print(r)
