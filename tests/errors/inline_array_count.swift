// expect-error: 5:12: expected '3' elements in inline array literal, but got '2'
struct Row {
    var cells: [3 of Int]
}
Row(cells: [1, 2])
