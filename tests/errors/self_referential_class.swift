// expect-error: 3:7: generic class 'Bottom' has self-referential generic requirements
class Top {}
class Bottom<T: Bottom<Top>> {}
