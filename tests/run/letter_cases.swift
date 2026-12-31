// What Unicode says about characters: titlecase letters are neither upper-
// nor lowercase, letters can be numbers, and numbers can be ideographs.
for text in ["ǅ", "Ⅳ", "ⅳ", "ⓐ", "一", "É", "ß", "ª", "7", "!"] {
    let c = Character(text)
    print(text, c.isUppercase, c.isLowercase, c.isCased, c.isLetter, c.isNumber)
}

// An operator that starts as a regular expression does.
infix operator /^/ : AdditionPrecedence
func /^/ (a: Int, b: Int) -> Int { a * 10 + b }
print(1 /^/ 2 /^/ 3)
