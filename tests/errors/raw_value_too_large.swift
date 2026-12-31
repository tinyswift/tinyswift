// expect-error: 2:55: integer literal is too large
enum Mask: UInt64 { case all = 0xFFFF_FFFF_FFFF_FFFF, one }
print(Mask.one)
