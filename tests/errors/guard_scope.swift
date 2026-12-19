func f(_ o: Int?) {
    guard let v = o else {
        print(v)
        return
    }
}
// expect-error: 3:15: cannot find 'v' in scope
