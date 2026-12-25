#include <stdint.h>
#include <stddef.h>
static int64_t store = 5;
void *maybe(int64_t ok) { return ok ? &store : NULL; }
int64_t is_null(const void *p) { return p == NULL; }
int64_t read_or(const void *p, int64_t d) { return p ? *(const int64_t *)p : d; }
