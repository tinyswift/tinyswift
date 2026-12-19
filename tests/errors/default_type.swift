// expect-error: 2:17: cannot convert value of type 'String' to specified type 'Int'
func f(x: Int = "one") -> Int {
    return x
}
