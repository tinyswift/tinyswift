// expect-error: 3:14: protocol 'Delegate' cannot be nested in a generic context
struct Table<Row> {
    protocol Delegate {}
}
