// expect-error: 5:5: expected a condition in '#expect'
import Testing

@Test func a() {
    #expect()
}
