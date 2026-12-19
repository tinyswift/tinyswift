let n = 3
switch n {
case 1:
default: print(1)
}
// expect-error: 3:1: 'case' label in a 'switch' must have at least one executable statement
