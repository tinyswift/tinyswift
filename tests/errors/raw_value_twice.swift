// expect-error: 2:33: raw value for enum case is not unique
enum A: UInt8 { case a = 1, b = 0x1 }
