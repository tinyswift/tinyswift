#include <stdint.h>
#include <stddef.h>
typedef struct db db;
typedef struct cursor *cursor_t;
int db_open(const char *name, db **out);
db *db_create(int64_t capacity);
int db_put(db *d, int64_t key, int64_t value);
int64_t db_get(const db *d, int64_t key);
cursor_t db_cursor(db *d);
int db_next(cursor_t c, int64_t *key);
void db_close(db *d);
void *db_userdata(db *d);
void db_set_userdata(db *d, void *p);
size_t db_copy(void *dst, const void *src, size_t n);
