// expect-error: 3:8: 'T' is not a member type of 'Box<Int>'
struct Box<T> { var held: T }
var x: Box<Int>.T = 1
