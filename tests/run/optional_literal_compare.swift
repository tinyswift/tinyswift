// A literal compared with an optional takes the optional's wrapped type.
let word = "~ab"
print(word.first == "~", word.last != "b", "a" == word.first)
let count: Int? = 3
print(count == 3, 3 == count, count != 4)
let ratio: Double? = 2.0
print(ratio == 2, 2.5 != ratio)
let none: Double? = nil
print(none == 2)
