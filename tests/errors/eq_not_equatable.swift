// expect-error: 5:7: binary operator '==' cannot be applied to two 'Tag' operands
struct Tag {
    var name: String
}
print(Tag(name: "a") == Tag(name: "a"))
