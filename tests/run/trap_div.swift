// expect-trap: Division by zero
func f(_ d: Int) -> Int { return 10 / d }
print("before")
print(f(0))
