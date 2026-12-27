#include <stdio.h>
#include <stdint.h>
void geo_greet(int64_t);
int32_t triple(int32_t n) { printf("in C\n"); geo_greet(1); printf("in C again\n"); return 3 * n; }
