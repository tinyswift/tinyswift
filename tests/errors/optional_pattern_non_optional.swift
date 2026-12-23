// expect-error: 3:13: '?' pattern cannot match values of non-optional type 'Int'
let n = 3
if case let m? = n {
    print(m)
}
