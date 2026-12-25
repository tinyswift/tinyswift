#include <stdint.h>
struct handle;
typedef struct node { int32_t value; struct node *next; const char *label; } node;
typedef struct { node *head; void *user; struct handle *h; } list;
int64_t count(const list *l);
int64_t argc_len(int argc, char **argv);
int open_handle(const char *path, struct handle **out);
list *make_list(void);
