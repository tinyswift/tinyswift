let nums = [1, 2]
print(nums.map { a, b in a })
// expect-error: 2:16: contextual closure type '(Int) -> <unknown>' expects 1 argument, but 2 were used in closure body
