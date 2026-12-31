// Raw values at the ends of what integers hold.
enum Mask: UInt64 {
    case most = 0xFFFF_FFFF_FFFF_FFFE, all
}
print(Mask.all.rawValue, Mask(rawValue: 18_446_744_073_709_551_614)!)
enum Low: Int64 {
    case least = -9_223_372_036_854_775_808, next
    case minusTwo = -2, minusOne, zero, one
}
print(Low.least.rawValue, Low.next.rawValue, Low.minusOne.rawValue, Low.zero.rawValue, Low.one.rawValue)
