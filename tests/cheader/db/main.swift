let d = db_create(8)
print(db_put(d, 1, 10), db_put(d, 2, 20), db_get(d, 2), db_get(d, 3))
let key = UnsafeMutablePointer<Int64>.allocate(capacity: 1)
let c = db_cursor(d)
var keys: [Int64] = []
while db_next(c, key) != 0 {
    keys.append(key.pointee)
}
print(keys)
key.deallocate()
db_set_userdata(d, UnsafeMutableRawPointer(c))
print(Int(bitPattern: db_userdata(d)) == Int(bitPattern: c))
db_close(d)
