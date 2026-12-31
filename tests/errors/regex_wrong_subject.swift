// expect-error: 3:6: expression pattern of type 'Regex<Substring>' cannot match values of type 'Int'
switch 1 {
case #/b/#: print(1)
default: print(2)
}
