#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define START_SIZE 128
#define BASE 62

enum errors {
    OK = 0,
    ARGC_ERROR,
    FILE_ERROR,
    ALLOC_ERROR,
    PARSE_ERROR
};

typedef struct node {
    char *name;
    size_t name_len;
    char *value;
    size_t value_len;
    unsigned long long hash;
    struct node *next;
} node;

typedef struct {
    node **buckets;
    size_t size;
    size_t count;
} table;

typedef struct {
    char *data;
    size_t len;
    size_t cap;
} strbuf;

static enum errors sb_init(strbuf *sb) {
    if (sb == NULL) return PARSE_ERROR;
    sb->cap = 64;
    sb->len = 0;
    sb->data = (char *)malloc(sb->cap);
    if (sb->data == NULL) return ALLOC_ERROR;
    sb->data[0] = '\0';
    return OK;
}

static void sb_free(strbuf *sb) {
    if (sb == NULL) return;
    free(sb->data);
    sb->data = NULL;
    sb->len = 0;
    sb->cap = 0;
}

static enum errors sb_append(strbuf *sb, const char *s, size_t n) {
    if (sb == NULL || s == NULL) return PARSE_ERROR;
    if (sb->len + n + 1 > sb->cap) {
        size_t new_cap = sb->cap;
        while (sb->len + n + 1 > new_cap) new_cap *= 2;
        char *tmp = (char *)realloc(sb->data, new_cap);
        if (tmp == NULL) return ALLOC_ERROR;
        sb->data = tmp;
        sb->cap = new_cap;
    }
    memcpy(sb->data + sb->len, s, n);
    sb->len += n;
    sb->data[sb->len] = '\0';
    return OK;
}

static enum errors read_file(const char *path, char **out) {
    if (path == NULL || out == NULL) return PARSE_ERROR;
    FILE *f = fopen(path, "rb");
    if (f == NULL) return FILE_ERROR;

    size_t cap = 1024;
    size_t len = 0;
    char *buf = (char *)malloc(cap);
    if (buf == NULL) { fclose(f); return ALLOC_ERROR; }

    for (;;) {
        if (len + 1 >= cap) {
            char *tmp = (char *)realloc(buf, cap * 2);
            if (tmp == NULL) { free(buf); fclose(f); return ALLOC_ERROR; }
            buf = tmp;
            cap *= 2;
        }
        size_t n = fread(buf + len, 1, cap - len - 1, f);
        if (n == 0) break;
        len += n;
    }
    buf[len] = '\0';
    fclose(f);
    *out = buf;
    return OK;
}

static int is_name_char(char c) {
    return (c >= '0' && c <= '9') || (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z');
}

static int is_name_start(char c) {
    return (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z');
}

static unsigned int char_value(char c) {
    if (c >= '0' && c <= '9') return (unsigned int)(c - '0');
    if (c >= 'A' && c <= 'Z') return (unsigned int)(c - 'A') + 10;
    return (unsigned int)(c - 'a') + 36;
}

static unsigned long long calc_hash(const char *s, size_t len) {
    unsigned long long h = 0;
    for (size_t i = 0; i < len; i++) {
        h = h * (unsigned long long)BASE + (unsigned long long)char_value(s[i]);
    }
    return h;
}

static char *dup_n(const char *s, size_t n) {
    char *res = (char *)malloc(n + 1);
    if (res == NULL) return NULL;
    memcpy(res, s, n);
    res[n] = '\0';
    return res;
}

static enum errors table_init(table *t) {
    if (t == NULL) return PARSE_ERROR;
    t->size = START_SIZE;
    t->count = 0;
    t->buckets = (node **)calloc(t->size, sizeof(node *));
    if (t->buckets == NULL) return ALLOC_ERROR;
    return OK;
}

static void table_free(table *t) {
    if (t == NULL || t->buckets == NULL) return;
    for (size_t i = 0; i < t->size; i++) {
        node *cur = t->buckets[i];
        while (cur != NULL) {
            node *next = cur->next;
            free(cur->name);
            free(cur->value);
            free(cur);
            cur = next;
        }
    }
    free(t->buckets);
    t->buckets = NULL;
    t->size = 0;
    t->count = 0;
}

static node *table_find(const table *t, const char *name, size_t len) {
    unsigned long long h = calc_hash(name, len);
    node *cur = t->buckets[(size_t)(h % t->size)];
    while (cur != NULL) {
        if (cur->name_len == len && cur->hash == h &&
            memcmp(cur->name, name, len) == 0) {
            return cur;
        }
        cur = cur->next;
    }
    return NULL;
}

static void chain_stats(const table *t, size_t *min_len, size_t *max_len) {
    *min_len = (size_t)-1;
    *max_len = 0;
    for (size_t i = 0; i < t->size; i++) {
        size_t len = 0;
        for (const node *cur = t->buckets[i]; cur != NULL; cur = cur->next) len++;
        if (len < *min_len) *min_len = len;
        if (len > *max_len) *max_len = len;
    }
}

static enum errors table_resize(table *t, size_t new_size) {
    node **new_buckets = (node **)calloc(new_size, sizeof(node *));
    if (new_buckets == NULL) return ALLOC_ERROR;
    for (size_t i = 0; i < t->size; i++) {
        node *cur = t->buckets[i];
        while (cur != NULL) {
            node *next = cur->next;
            size_t idx = (size_t)(cur->hash % new_size);
            cur->next = new_buckets[idx];
            new_buckets[idx] = cur;
            cur = next;
        }
    }
    free(t->buckets);
    t->buckets = new_buckets;
    t->size = new_size;
    return OK;
}

static enum errors table_rebalance(table *t) {
    if (t->count < 2) return OK;
    size_t limit = t->count * 8;
    if (limit < START_SIZE) limit = START_SIZE;

    for (;;) {
        size_t min_len = 0, max_len = 0;
        chain_stats(t, &min_len, &max_len);
        if (max_len < min_len * 2) break;
        if (t->size >= limit) break;
        enum errors err = table_resize(t, t->size * 2);
        if (err != OK) return err;
    }
    return OK;
}

static enum errors table_insert(table *t, const char *name, size_t nlen,
                                const char *value, size_t vlen) {
    if (t == NULL || name == NULL || value == NULL || nlen == 0) return PARSE_ERROR;

    char *new_value = dup_n(value, vlen);
    if (new_value == NULL) return ALLOC_ERROR;

    node *found = table_find(t, name, nlen);
    if (found != NULL) {
        free(found->value);
        found->value = new_value;
        found->value_len = vlen;
        return OK;
    }

    node *n = (node *)malloc(sizeof(node));
    char *new_name = dup_n(name, nlen);
    if (n == NULL || new_name == NULL) {
        free(n);
        free(new_name);
        free(new_value);
        return ALLOC_ERROR;
    }
    n->name = new_name;
    n->name_len = nlen;
    n->value = new_value;
    n->value_len = vlen;
    n->hash = calc_hash(name, nlen);
    size_t idx = (size_t)(n->hash % t->size);
    n->next = t->buckets[idx];
    t->buckets[idx] = n;
    t->count++;

    return table_rebalance(t);
}

static enum errors parse_defines(const char *text, table *t, const char **rest) {
    if (text == NULL || t == NULL || rest == NULL) return PARSE_ERROR;
    const char *p = text;

    while (strncmp(p, "#define", 7) == 0 && (p[7] == ' ' || p[7] == '\t')) {
        p += 7;
        while (*p == ' ' || *p == '\t') p++;

        const char *name = p;
        if (!is_name_start(*p)) return PARSE_ERROR;
        while (is_name_char(*p)) p++;
        size_t nlen = (size_t)(p - name);
        if (nlen == 0) return PARSE_ERROR;

        if (*p != ' ' && *p != '\t' && *p != '\n' && *p != '\r' && *p != '\0')
            return PARSE_ERROR;

        while (*p == ' ' || *p == '\t') p++;

        const char *value = p;
        while (*p != '\0' && *p != '\n') p++;
        size_t vlen = (size_t)(p - value);
        if (vlen > 0 && value[vlen - 1] == '\r') vlen--;

        enum errors err = table_insert(t, name, nlen, value, vlen);
        if (err != OK) return err;

        if (*p == '\n') p++;
    }
    *rest = p;
    return OK;
}

static enum errors replace_text(const table *t, const char *text, strbuf *out) {
    if (t == NULL || text == NULL || out == NULL) return PARSE_ERROR;

    size_t i = 0;
    while (text[i] != '\0') {
        enum errors err;
        if (is_name_char(text[i])) {
            size_t j = i;
            while (is_name_char(text[j])) j++;
            const node *found = table_find(t, text + i, j - i);
            if (found != NULL) {
                err = sb_append(out, found->value, found->value_len);
            } else {
                err = sb_append(out, text + i, j - i);
            }
            i = j;
        } else {
            err = sb_append(out, text + i, 1);
            i++;
        }
        if (err != OK) return err;
    }
    return OK;
}

int main(int argc, char *argv[]) {
    if (argc != 2) {
        fprintf(stderr, "Использование: %s <файл>\n", argv[0]);
        return ARGC_ERROR;
    }

    char *text = NULL;
    enum errors err = read_file(argv[1], &text);
    switch (err) {
        case OK: break;
        case FILE_ERROR:
            fprintf(stderr, "Не удалось открыть файл '%s'\n", argv[1]);
            return err;
        case ALLOC_ERROR:
            fprintf(stderr, "Ошибка выделения памяти\n");
            return err;
        default:
            fprintf(stderr, "Непредвиденная ситуация\n");
            return err;
    }

    table t;
    err = table_init(&t);
    if (err != OK) {
        fprintf(stderr, "Ошибка выделения памяти\n");
        free(text);
        return err;
    }

    const char *rest = NULL;
    err = parse_defines(text, &t, &rest);
    switch (err) {
        case OK: break;
        case PARSE_ERROR:
            fprintf(stderr, "Некорректная директива #define\n");
            table_free(&t); free(text); return err;
        case ALLOC_ERROR:
            fprintf(stderr, "Ошибка выделения памяти\n");
            table_free(&t); free(text); return err;
        default:
            fprintf(stderr, "Непредвиденная ситуация\n");
            table_free(&t); free(text); return err;
    }

    strbuf result;
    err = sb_init(&result);
    if (err != OK) {
        fprintf(stderr, "Ошибка выделения памяти\n");
        table_free(&t); free(text); return err;
    }

    err = replace_text(&t, rest, &result);
    switch (err) {
        case OK:
            fwrite(result.data, 1, result.len, stdout);
            break;
        case ALLOC_ERROR:
            fprintf(stderr, "Ошибка выделения памяти\n");
            break;
        default:
            fprintf(stderr, "Непредвиденная ситуация\n");
            break;
    }

    sb_free(&result);
    table_free(&t);
    free(text);
    return err == OK ? OK : err;
}
