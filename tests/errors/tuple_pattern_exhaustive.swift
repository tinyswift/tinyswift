// expect-error: 3:1: switch must be exhaustive
let t = (true, 1)
switch t {
case (true, _):
    print(1)
}
