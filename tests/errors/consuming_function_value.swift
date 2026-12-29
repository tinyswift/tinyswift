// expect-error: 6:6: functions with 'consuming' parameters of noncopyable types cannot be used as values yet ('eat')
// Swift lends the value; tinyswift would destroy it while `lend` uses it.
struct NC: ~Copyable {}
func lend(_ body: (borrowing NC) -> Void) { body(NC()) }
func eat(_ x: consuming NC) {}
lend(eat)
