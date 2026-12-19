// flags: --no-alloc
// expect-error: 3:10: iterating over the characters of a string allocates memory
for c in "abc" {
    print(c)
}
