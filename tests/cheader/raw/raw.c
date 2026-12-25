#include <stdint.h>
#include <string.h>
static int32_t table[4] = {10, 20, 30, 40};
typedef struct { double x, y; } pt;
static pt origin = {1.5, -2.5};
void *get_table(void) { return table; }
const void *get_origin(void) { return &origin; }
void fill_bytes(void *dst, int64_t n, int64_t v) { memset(dst, (int)v, (size_t)n); }
int64_t sum_i32(const void *p, int64_t n) { const int32_t *q = p; int64_t s = 0; for (int64_t i = 0; i < n; i++) s += q[i]; return s; }
