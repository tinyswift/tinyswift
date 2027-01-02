// expect-error: 4:35: a test function with parameters needs 'arguments:' in '@Test'
import Testing

@Test(, : [1] arguments [2]) func a(n: Int, m m: Int, o: Int) {}
