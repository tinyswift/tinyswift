// Two parameters of types with the same name.
func f(_ i: some Collection, _ j: some Collection) { print(i.count + j.dropFirst().count) }
f([1], "abc")
