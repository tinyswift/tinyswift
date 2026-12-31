// expect-error: 2:7: value of tuple type '(Substring, Substring)' has no member '3'
print("x".wholeMatch(of: #/(a)/#)!.3)
