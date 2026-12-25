#include "db.h"
#include <stdlib.h>
#include <string.h>
struct db { int64_t cap, n; int64_t *keys, *vals; void *ud; };
struct cursor { db *d; int64_t i; };
db *db_create(int64_t capacity) { db *d = calloc(1, sizeof *d); d->cap = capacity; d->keys = calloc(capacity, 8); d->vals = calloc(capacity, 8); return d; }
int db_open(const char *name, db **out) { (void)name; *out = db_create(4); return 0; }
int db_put(db *d, int64_t key, int64_t value) { if (d->n == d->cap) return 1; d->keys[d->n] = key; d->vals[d->n++] = value; return 0; }
int64_t db_get(const db *d, int64_t key) { for (int64_t i = 0; i < d->n; i++) if (d->keys[i] == key) return d->vals[i]; return -1; }
cursor_t db_cursor(db *d) { cursor_t c = malloc(sizeof *c); c->d = d; c->i = 0; return c; }
int db_next(cursor_t c, int64_t *key) { if (c->i >= c->d->n) { free(c); return 0; } *key = c->d->keys[c->i++]; return 1; }
void db_close(db *d) { free(d->keys); free(d->vals); free(d); }
void *db_userdata(db *d) { return d->ud; }
void db_set_userdata(db *d, void *p) { d->ud = p; }
size_t db_copy(void *dst, const void *src, size_t n) { memcpy(dst, src, n); return n; }
