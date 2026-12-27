#ifndef VALUES_H
#define VALUES_H
/* What a header can say that must not become a wrong value. */
#define MODE 0644
#define LOWEST (-0x10)
#define EVERYTHING "/*"
#define ONE_LINE "//"
#define TWICE(x) 2
#define NINE 09

enum access { READ = 010, WRITE = 0x10u, NEXT, SHIFTED = 1 << 3, AFTER_SHIFTED, KNOWN = -5 };

#ifdef WIDE
typedef long long number;
#else
typedef int number;
#endif

typedef struct {
    int repeat;
    number in[2];
} options; // don't stop here

int after_all(int in);
number total(const options *o);
#endif
