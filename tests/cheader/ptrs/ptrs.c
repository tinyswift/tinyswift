#include <stddef.h>
#include <stdint.h>
#include <string.h>

typedef struct {
    const char *name;
    int32_t *values;
    int64_t count;
} series;

static int32_t data[3] = {4, 5, 6};
static series fixed = {"fixed", data, 3};

series *make_series(void) { return &fixed; }

int64_t series_sum(const series *s) {
    int64_t total = (int64_t)strlen(s->name);
    for (int64_t i = 0; i < s->count; i++) total += s->values[i];
    return total;
}

int64_t series_count(series s) { return s.count; }

int64_t total_length(char **words, int64_t n) {
    int64_t total = 0;
    for (int64_t i = 0; i < n; i++) total += (int64_t)strlen(words[i]);
    return total;
}

void first_word(const char **out) { *out = "hello"; }

int32_t *find(int32_t *xs, int64_t n, int32_t v) {
    for (int64_t i = 0; i < n; i++)
        if (xs[i] == v) return xs + i;
    return NULL;
}

int64_t length(const char *s) { return s ? (int64_t)strlen(s) : -1; }
