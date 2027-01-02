// Texts with hexadecimal numbers as `Double`s.
for text in [
    "0x1p3", "0x1.8", "-0x1.8p1", "0XFF", "+0x.8P-1", "0x1.fffffffffffffp1023", "0x1p-1074", "0x1p-1075", "0x1p1024",
    "0x1.00000000000008p0", "0x1.000000000000081p0", "0x123456789abcdef01234", "0x0p9", "0x", "0x1p", "0x1p+", "0xg",
    "0x1.2.3", "0x1 ", "0x.p1", "1x2",
] {
    print(text, Double(text).map { "\($0)" } ?? "nil")
}
print(Float("0x1.8p2")!, Double("0x10")! == 16)
