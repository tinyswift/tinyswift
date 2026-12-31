// expect-error: 2:26: integer literal '300' overflows when stored into 'UInt8'
enum A: UInt8 { case a = 300, b }
