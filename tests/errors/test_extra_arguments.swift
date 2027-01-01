// expect-error: 4:31: a test function without parameters cannot have 'arguments:'
import Testing

@Test(arguments: [1, 2]) func a() {}
