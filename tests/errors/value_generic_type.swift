// expect-error: 3:23: 'UInt8' is not a supported value type for 'size'
// (Only `Int` can be.)
struct Ring<let size: UInt8> {}
