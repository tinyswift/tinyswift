// expect-error: 4:33: a test function needs one parameter for each collection
import Testing

@Test(arguments: [1], [2]) func a(n: Int, m: Int, o: Int) {}
