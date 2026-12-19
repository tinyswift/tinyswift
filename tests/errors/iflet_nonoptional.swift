let a = 1
if let b = a { print(b) }
// expect-error: 2:12: initializer for conditional binding must have Optional type, not 'Int'
