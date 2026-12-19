let s = "ab"
print("start")
let c = Character(s)
print(c)
// expect-trap: Can't form a Character from a String containing more than one extended grapheme cluster
