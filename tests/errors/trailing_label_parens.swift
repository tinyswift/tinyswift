// expect-error: 3:1: no 'repeatTimes' accepts the argument labels '(_:_:)'
func repeatTimes(_ n: Int, perform action: (Int) -> Void) {}
repeatTimes(2, { print($0) })
