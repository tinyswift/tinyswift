// expect-error: 4:6: tuple pattern has 3 elements, but the value has 2
let t = (1, 2)
switch t {
case (1, 2, 3):
    print(1)
default:
    break
}
