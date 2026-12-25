print("start")
let n: Int = await withCheckedContinuation { c in
    c.resume(returning: 1)
    c.resume(returning: 2)
}
// expect-trap: SWIFT TASK CONTINUATION MISUSE: tried to resume its continuation more than once
print(n)
