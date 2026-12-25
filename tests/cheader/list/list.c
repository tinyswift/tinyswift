#include "list.h"
#include <string.h>
struct handle { int x; };
static struct handle H = {42};
int64_t count(const list *l) { int64_t n = 0; for (node *p = l->head; p; p = p->next) n += p->value; return n; }
int64_t argc_len(int argc, char **argv) { int64_t n = 0; for (int i = 0; i < argc; i++) n += strlen(argv[i]); return n; }
int open_handle(const char *path, struct handle **out) { *out = &H; return (int)strlen(path); }
static node n2 = {5, 0, "b"}, n1 = {3, &n2, "a"};
static list L = {&n1, 0, &H};
list *make_list(void) { return &L; }
