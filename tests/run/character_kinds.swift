for c in "aF9gZé＋$€+Ａß😀" as String {
    print(
        c, c.isHexDigit, c.hexDigitValue ?? -1, c.isWholeNumber, c.wholeNumberValue ?? -1, c.isCased, c.isSymbol,
        c.isCurrencySymbol)
}
print("0xBEEF".dropFirst(2).reduce(0) { $0 * 16 + $1.hexDigitValue! })
