#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <limits.h>
#include <stdarg.h>
#include <time.h>

#define ALPHA 26
#define MAX_ARGS 5
#define EPS 1e-9

enum errors {
    OK = 0,
    ARGC_ERROR,
    FILE_ERROR,
    ALLOC_ERROR,
    PARSE_ERROR,
    SYNTAX_ERROR,
    RANGE_ERROR,
    NAME_ERROR,
    EMPTY_ERROR,
    UNKNOWN_COMMAND
};

typedef struct {
    int *data;
    size_t size;
} array;

typedef struct {
    array arr[ALPHA];
} interp;

typedef struct {
    char *data;
    size_t len;
    size_t cap;
} strbuf;

typedef struct {
    int val;
    unsigned int key;
} keyed;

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

static enum errors sb_appendf(strbuf *sb, const char *fmt, ...) {
    char tmp[512];
    va_list ap;
    va_start(ap, fmt);
    int n = vsnprintf(tmp, sizeof(tmp), fmt, ap);
    va_end(ap);
    if (n < 0 || (size_t)n >= sizeof(tmp)) return RANGE_ERROR;
    return sb_append(sb, tmp, (size_t)n);
}

static enum errors read_file(const char *path, char **out) {
    if (path == NULL || out == NULL) return PARSE_ERROR;
    FILE *f = fopen(path, "rb");
    if (f == NULL) return FILE_ERROR;

    size_t cap = 1024, len = 0;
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

static char *trim(char *s) {
    while (isspace((unsigned char)*s)) s++;
    size_t len = strlen(s);
    while (len > 0 && isspace((unsigned char)s[len - 1])) s[--len] = '\0';
    return s;
}

static int str_ieq(const char *a, const char *b) {
    while (*a != '\0' && *b != '\0') {
        if (tolower((unsigned char)*a) != tolower((unsigned char)*b)) return 0;
        a++; b++;
    }
    return *a == *b;
}

static enum errors parse_int(const char *s, int *out) {
    if (s == NULL || out == NULL || *s == '\0') return PARSE_ERROR;
    int i = 0, neg = 0;
    if (s[0] == '-' || s[0] == '+') { neg = (s[0] == '-'); i = 1; }
    if (s[i] == '\0') return PARSE_ERROR;

    long long v = 0;
    while (s[i] != '\0') {
        if (!isdigit((unsigned char)s[i])) return PARSE_ERROR;
        v = v * 10 + (s[i] - '0');
        if (v > (long long)INT_MAX + 1) return RANGE_ERROR;
        i++;
    }
    if (neg) v = -v;
    if (v > INT_MAX || v < INT_MIN) return RANGE_ERROR;
    *out = (int)v;
    return OK;
}

static enum errors parse_index(const char *s, size_t *out) {
    int v = 0;
    enum errors err = parse_int(s, &v);
    if (err != OK) return err;
    if (v < 0) return RANGE_ERROR;
    *out = (size_t)v;
    return OK;
}

static enum errors parse_name(const char *s, int *idx) {
    if (s == NULL || idx == NULL) return PARSE_ERROR;
    if (strlen(s) != 1 || !isalpha((unsigned char)s[0])) return NAME_ERROR;
    *idx = toupper((unsigned char)s[0]) - 'A';
    return OK;
}

static enum errors split_args(char *s, char **args, int max, int *count) {
    *count = 0;
    if (*trim(s) == '\0') return OK;
    char *p = s;
    for (;;) {
        if (*count >= max) return SYNTAX_ERROR;
        char *comma = strchr(p, ',');
        if (comma != NULL) *comma = '\0';
        args[*count] = trim(p);
        (*count)++;
        if (comma == NULL) break;
        p = comma + 1;
    }
    return OK;
}

static enum errors array_set(array *a, const int *src, size_t n) {
    int *copy = NULL;
    if (n > 0) {
        copy = (int *)malloc(n * sizeof(int));
        if (copy == NULL) return ALLOC_ERROR;
        memcpy(copy, src, n * sizeof(int));
    }
    free(a->data);
    a->data = copy;
    a->size = n;
    return OK;
}

static void interp_free(interp *in) {
    for (int i = 0; i < ALPHA; i++) {
        free(in->arr[i].data);
        in->arr[i].data = NULL;
        in->arr[i].size = 0;
    }
}

static int cmp_asc(const void *x, const void *y) {
    int a = *(const int *)x, b = *(const int *)y;
    return (a > b) - (a < b);
}

static int cmp_desc(const void *x, const void *y) {
    return cmp_asc(y, x);
}

static int cmp_key(const void *x, const void *y) {
    unsigned int a = ((const keyed *)x)->key;
    unsigned int b = ((const keyed *)y)->key;
    return (a > b) - (a < b);
}

static enum errors cmd_load(array *a, const char *path) {
    FILE *f = fopen(path, "r");
    if (f == NULL) return FILE_ERROR;

    size_t cap = 16, n = 0;
    int *buf = (int *)malloc(cap * sizeof(int));
    if (buf == NULL) { fclose(f); return ALLOC_ERROR; }

    char token[256];
    while (fscanf(f, "%255s", token) == 1) {
        int v = 0;
        if (parse_int(token, &v) != OK) continue;
        if (n == cap) {
            int *tmp = (int *)realloc(buf, cap * 2 * sizeof(int));
            if (tmp == NULL) { free(buf); fclose(f); return ALLOC_ERROR; }
            buf = tmp;
            cap *= 2;
        }
        buf[n++] = v;
    }
    fclose(f);

    enum errors err = array_set(a, buf, n);
    free(buf);
    return err;
}

static enum errors cmd_save(const array *a, const char *path) {
    FILE *f = fopen(path, "w");
    if (f == NULL) return FILE_ERROR;
    for (size_t i = 0; i < a->size; i++) {
        fprintf(f, "%d%c", a->data[i], i + 1 == a->size ? '\n' : ' ');
    }
    fclose(f);
    return OK;
}

static enum errors cmd_rand(array *a, const char *s_count, const char *s_lb, const char *s_rb) {
    size_t count = 0;
    int lb = 0, rb = 0;
    enum errors err = parse_index(s_count, &count);
    if (err != OK) return err;
    err = parse_int(s_lb, &lb);
    if (err != OK) return err;
    err = parse_int(s_rb, &rb);
    if (err != OK) return err;
    if (lb > rb) return RANGE_ERROR;

    unsigned long long range = (unsigned long long)((long long)rb - lb) + 1ULL;
    int *buf = NULL;
    if (count > 0) {
        buf = (int *)malloc(count * sizeof(int));
        if (buf == NULL) return ALLOC_ERROR;
    }
    for (size_t i = 0; i < count; i++) {
        unsigned long long r = ((unsigned long long)rand() * (RAND_MAX + 1ULL) + (unsigned long long)rand()) % range;
        buf[i] = (int)((long long)lb + (long long)r);
    }
    err = array_set(a, buf, count);
    free(buf);
    return err;
}

static enum errors cmd_concat(array *a, const array *b) {
    if (b->size == 0) return OK;
    size_t old = a->size;
    size_t add = b->size;

    int *tmp = (int *)realloc(a->data, (old + add) * sizeof(int));
    if (tmp == NULL) return ALLOC_ERROR;
    a->data = tmp;
    memcpy(a->data + old, b->data, add * sizeof(int));
    a->size = old + add;
    return OK;
}

static void cmd_free(array *a) {
    free(a->data);
    a->data = NULL;
    a->size = 0;
}

static enum errors cmd_remove(array *a, const char *s_pos, const char *s_cnt) {
    size_t pos = 0, cnt = 0;
    enum errors err = parse_index(s_pos, &pos);
    if (err != OK) return err;
    err = parse_index(s_cnt, &cnt);
    if (err != OK) return err;
    if (pos > a->size || cnt > a->size - pos) return RANGE_ERROR;

    memmove(a->data + pos, a->data + pos + cnt, (a->size - pos - cnt) * sizeof(int));
    a->size -= cnt;
    return OK;
}

static enum errors cmd_copy(const array *src, const char *s_from, const char *s_to, array *dst) {
    size_t from = 0, to = 0;
    enum errors err = parse_index(s_from, &from);
    if (err != OK) return err;
    err = parse_index(s_to, &to);
    if (err != OK) return err;
    if (from > to || to >= src->size) return RANGE_ERROR;
    return array_set(dst, src->data + from, to - from + 1);
}

static enum errors cmd_shuffle(array *a) {
    if (a->size < 2) return OK;
    keyed *buf = (keyed *)malloc(a->size * sizeof(keyed));
    if (buf == NULL) return ALLOC_ERROR;

    for (size_t i = 0; i < a->size; i++) {
        buf[i].val = a->data[i];
        buf[i].key = ((unsigned int)rand() << 16) ^ (unsigned int)rand();
    }
    qsort(buf, a->size, sizeof(keyed), cmp_key);
    for (size_t i = 0; i < a->size; i++) a->data[i] = buf[i].val;
    free(buf);
    return OK;
}

static enum errors cmd_stats(const array *a, strbuf *out) {
    if (a->size == 0) return EMPTY_ERROR;
    size_t imax = 0, imin = 0;
    double sum = 0.0;

    for (size_t i = 0; i < a->size; i++) {
        if (a->data[i] > a->data[imax]) imax = i;
        if (a->data[i] < a->data[imin]) imin = i;
        sum += (double)a->data[i];
    }
    double avg = sum / (double)a->size;
    double dev = 0.0;

    for (size_t i = 0; i < a->size; i++) {
        double d = (double)a->data[i] - avg;
        if (d < 0) d = -d;
        if (d > dev + EPS) dev = d;
    }

    int *sorted = (int *)malloc(a->size * sizeof(int));
    if (sorted == NULL) return ALLOC_ERROR;
    memcpy(sorted, a->data, a->size * sizeof(int));
    qsort(sorted, a->size, sizeof(int), cmp_asc);

    size_t best_cnt = 0;
    int best_val = sorted[0];
    size_t i = 0;
    while (i < a->size) {
        size_t j = i;
        while (j < a->size && sorted[j] == sorted[i]) j++;
        if (j - i >= best_cnt) {
            best_cnt = j - i;
            best_val = sorted[i];
        }
        i = j;
    }
    free(sorted);

    enum errors err = sb_appendf(out, "Размер: %zu\n", a->size);
    if (err == OK) err = sb_appendf(out, "Максимум: %d (индекс %zu)\n", a->data[imax], imax);
    if (err == OK) err = sb_appendf(out, "Минимум: %d (индекс %zu)\n", a->data[imin], imin);
    if (err == OK) err = sb_appendf(out, "Чаще всего: %d (%zu раз)\n", best_val, best_cnt);
    if (err == OK) err = sb_appendf(out, "Среднее: %.4f\n", avg);
    if (err == OK) err = sb_appendf(out, "Макс. отклонение от среднего: %.4f\n", dev);
    return err;
}

static enum errors cmd_print(const array *a, char **args, int n, strbuf *out) {
    size_t from = 0, to = 0;
    enum errors err;

    if (n == 2 && str_ieq(args[1], "all")) {
        if (a->size == 0) return EMPTY_ERROR;
        from = 0;
        to = a->size - 1;
    } else if (n == 2) {
        err = parse_index(args[1], &from);
        if (err != OK) return err;
        to = from;
    } else {
        err = parse_index(args[1], &from);
        if (err != OK) return err;
        err = parse_index(args[2], &to);
        if (err != OK) return err;
    }

    if (from > to || to >= a->size) return RANGE_ERROR;
    for (size_t i = from; i <= to; i++) {
        err = sb_appendf(out, "%d%c", a->data[i], i == to ? '\n' : ' ');
        if (err != OK) return err;
    }
    return OK;
}

static enum errors execute(interp *in, char *stmt, strbuf *out) {
    char *p = trim(stmt);
    if (*p == '\0') return OK;

    char *word = p;
    while (isalpha((unsigned char)*p)) p++;
    size_t wl = (size_t)(p - word);

    char cmd[16];
    if (wl == 0 || wl >= sizeof(cmd)) return SYNTAX_ERROR;
    for (size_t i = 0; i < wl; i++) cmd[i] = (char)tolower((unsigned char)word[i]);
    cmd[wl] = '\0';

    char *rest = trim(p);
    size_t rl = strlen(rest);
    if (rl > 0 && rest[0] == '(') {
        if (rest[rl - 1] != ')') return SYNTAX_ERROR;
        rest[rl - 1] = '\0';
        rest = trim(rest + 1);
    }

    int idx[2] = {0, 0};
    enum errors err;

    if (strcmp(cmd, "sort") == 0) {
        size_t len = strlen(rest);
        if (len < 2 || (rest[len - 1] != '+' && rest[len - 1] != '-')) return SYNTAX_ERROR;
        char sign = rest[len - 1];
        rest[len - 1] = '\0';

        err = parse_name(trim(rest), &idx[0]);
        if (err != OK) return err;

        array *a = &in->arr[idx[0]];
        if (a->size > 1) {
            qsort(a->data, a->size, sizeof(int), (int (*)(const void *, const void *))(sign == '+' ? cmp_asc : cmp_desc));
        }
        return OK;
    }

    char *args[MAX_ARGS];
    int n = 0;
    err = split_args(rest, args, MAX_ARGS, &n);
    if (err != OK) return err;

    if (strcmp(cmd, "load") == 0) {
        if (n != 2) return SYNTAX_ERROR;
        err = parse_name(args[0], &idx[0]);
        return err != OK ? err : cmd_load(&in->arr[idx[0]], args[1]);
    }
    if (strcmp(cmd, "save") == 0) {
        if (n != 2) return SYNTAX_ERROR;
        err = parse_name(args[0], &idx[0]);
        return err != OK ? err : cmd_save(&in->arr[idx[0]], args[1]);
    }
    if (strcmp(cmd, "rand") == 0) {
        if (n != 4) return SYNTAX_ERROR;
        err = parse_name(args[0], &idx[0]);
        return err != OK ? err : cmd_rand(&in->arr[idx[0]], args[1], args[2], args[3]);
    }
    if (strcmp(cmd, "concat") == 0) {
        if (n != 2) return SYNTAX_ERROR;
        err = parse_name(args[0], &idx[0]);
        if (err != OK) return err;
        err = parse_name(args[1], &idx[1]);
        return err != OK ? err : cmd_concat(&in->arr[idx[0]], &in->arr[idx[1]]);
    }
    if (strcmp(cmd, "free") == 0) {
        if (n != 1) return SYNTAX_ERROR;
        err = parse_name(args[0], &idx[0]);
        if (err != OK) return err;
        cmd_free(&in->arr[idx[0]]);
        return OK;
    }
    if (strcmp(cmd, "remove") == 0) {
        if (n != 3) return SYNTAX_ERROR;
        err = parse_name(args[0], &idx[0]);
        return err != OK ? err : cmd_remove(&in->arr[idx[0]], args[1], args[2]);
    }
    if (strcmp(cmd, "copy") == 0) {
        if (n != 4) return SYNTAX_ERROR;
        err = parse_name(args[0], &idx[0]);
        if (err != OK) return err;
        err = parse_name(args[3], &idx[1]);
        return err != OK ? err : cmd_copy(&in->arr[idx[0]], args[1], args[2], &in->arr[idx[1]]);
    }
    if (strcmp(cmd, "shuffle") == 0) {
        if (n != 1) return SYNTAX_ERROR;
        err = parse_name(args[0], &idx[0]);
        return err != OK ? err : cmd_shuffle(&in->arr[idx[0]]);
    }
    if (strcmp(cmd, "stats") == 0) {
        if (n != 1) return SYNTAX_ERROR;
        err = parse_name(args[0], &idx[0]);
        return err != OK ? err : cmd_stats(&in->arr[idx[0]], out);
    }
    if (strcmp(cmd, "print") == 0) {
        if (n < 2 || n > 3) return SYNTAX_ERROR;
        err = parse_name(args[0], &idx[0]);
        return err != OK ? err : cmd_print(&in->arr[idx[0]], args, n, out);
    }
    return UNKNOWN_COMMAND;
}

int main(int argc, char *argv[]) {
    if (argc != 2) {
        fprintf(stderr, "Использование: %s <файл с инструкциями>\n", argv[0]);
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

    srand((unsigned int)time(NULL));
    interp in = {0};

    char *p = text;
    int number = 0;
    int fatal = 0;

    while (*p != '\0') {
        char *end = strchr(p, ';');
        char *next = (end != NULL) ? end + 1 : p + strlen(p);
        if (end != NULL) *end = '\0';
        if (*trim(p) == '\0') { p = next; continue; }
        number++;

        strbuf out;
        err = sb_init(&out);
        if (err != OK) {
            fprintf(stderr, "Ошибка выделения памяти\n");
            fatal = 1;
            break;
        }

        err = execute(&in, p, &out);
        switch (err) {
            case OK: fwrite(out.data, 1, out.len, stdout); break;
            case FILE_ERROR: fprintf(stderr, "Инструкция %d: ошибка работы с файлом\n", number); break;
            case SYNTAX_ERROR: fprintf(stderr, "Инструкция %d: синтаксическая ошибка\n", number); break;
            case PARSE_ERROR: fprintf(stderr, "Инструкция %d: некорректное число\n", number); break;
            case RANGE_ERROR: fprintf(stderr, "Инструкция %d: значение или индекс вне допустимого диапазона\n", number); break;
            case NAME_ERROR: fprintf(stderr, "Инструкция %d: имя массива должно быть буквой A-Z\n", number); break;
            case EMPTY_ERROR: fprintf(stderr, "Инструкция %d: массив пуст\n", number); break;
            case UNKNOWN_COMMAND: fprintf(stderr, "Инструкция %d: неизвестная команда\n", number); break;
            case ALLOC_ERROR:
                fprintf(stderr, "Ошибка выделения памяти\n");
                fatal = 1;
                break;
            default: fprintf(stderr, "Непредвиденная ситуация\n"); break;
        }
        sb_free(&out);
        if (fatal) break;
        p = next;
    }

    interp_free(&in);
    free(text);
    return fatal ? ALLOC_ERROR : OK;
}