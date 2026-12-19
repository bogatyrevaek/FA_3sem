#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <math.h>

#define EPS 1e-9
#define ALPHABET_SIZE 36
#define MAX_NAME 4096
#define MAX_POWER 1000000L
#define MAX_TERMS 5000
#define MAX_COMPOSE_POWER 1000L
#define MAX_ARGS 2

enum errors {
    OK = 0,
    ARGC_ERROR,
    FILE_ERROR,
    PARSE_ERROR,
    RANGE_ERROR,
    MEMORY_ERROR,
    INPUT_ERROR,
    NOT_FOUND_ERROR,
    DUPLICATE_ERROR,
    OVERFLOW_ERROR
};

typedef struct TrieNode {
    struct TrieNode *children[ALPHABET_SIZE];
    long power;
} TrieNode;

typedef struct Monomial {
    double coef;
    TrieNode *vars;
    struct Monomial *prev;
    struct Monomial *next;
} Monomial;

typedef struct Polynomial {
    Monomial *head;
    Monomial *tail;
    size_t size;
} Polynomial;

typedef struct Variable {
    char *name;
    long power;
    double value;
} Variable;

typedef struct VarList {
    Variable *data;
    size_t size;
    size_t capacity;
} VarList;

typedef enum command {
    CMD_ADD,
    CMD_SUB,
    CMD_MULT,
    CMD_EVAL,
    CMD_DERIV,
    CMD_CMPS,
    CMD_GRAD,
    CMD_INTEG,
    CMD_UNKNOWN
} command;

static int char_index(char c) {
    if (isdigit((unsigned char)c)) {
        return c - '0';
    }
    if (isalpha((unsigned char)c)) {
        return tolower((unsigned char)c) - 'a' + 10;
    }
    return -1;
}

static char index_char(int i) {
    return (char)(i < 10 ? '0' + i : 'a' + i - 10);
}

static void trie_free(TrieNode *node) {
    if (node == NULL) {
        return;
    }
    for (int i = 0; i < ALPHABET_SIZE; ++i) {
        trie_free(node->children[i]);
    }
    free(node);
}

static int trie_is_empty(const TrieNode *node) {
    if (node->power != 0) {
        return 0;
    }
    for (int i = 0; i < ALPHABET_SIZE; ++i) {
        if (node->children[i] != NULL) {
            return 0;
        }
    }
    return 1;
}

static enum errors trie_add(TrieNode **node, const char *name, long delta) {
    if (node == NULL || name == NULL) {
        return INPUT_ERROR;
    }
    if (*node == NULL) {
        *node = (TrieNode *)calloc(1, sizeof(TrieNode));
        if (*node == NULL) {
            return MEMORY_ERROR;
        }
    }
    enum errors err = OK;
    if (*name == '\0') {
        long sum = (*node)->power + delta;
        if (sum > MAX_POWER || sum < -MAX_POWER) {
            err = OVERFLOW_ERROR;
        } else {
            (*node)->power = sum;
        }
    } else {
        int i = char_index(*name);
        err = i < 0 ? PARSE_ERROR : trie_add(&(*node)->children[i], name + 1, delta);
    }
    if (trie_is_empty(*node)) {
        free(*node);
        *node = NULL;
    }
    return err;
}

static enum errors trie_copy(const TrieNode *src, TrieNode **dst) {
    *dst = NULL;
    if (src == NULL) {
        return OK;
    }
    TrieNode *node = (TrieNode *)calloc(1, sizeof(TrieNode));
    if (node == NULL) {
        return MEMORY_ERROR;
    }
    node->power = src->power;
    for (int i = 0; i < ALPHABET_SIZE; ++i) {
        if (trie_copy(src->children[i], &node->children[i]) != OK) {
            trie_free(node);
            return MEMORY_ERROR;
        }
    }
    *dst = node;
    return OK;
}

static long trie_degree(const TrieNode *node) {
    if (node == NULL) {
        return 0;
    }
    long sum = node->power;
    for (int i = 0; i < ALPHABET_SIZE; ++i) {
        sum += trie_degree(node->children[i]);
    }
    return sum;
}

static int trie_compare(const TrieNode *a, const TrieNode *b) {
    if (a == NULL || b == NULL) {
        if (a == b) return 0;
        return a != NULL ? -1 : 1;
    }
    if (a->power != b->power) {
        return a->power > b->power ? -1 : 1;
    }
    for (int i = 0; i < ALPHABET_SIZE; ++i) {
        int res = trie_compare(a->children[i], b->children[i]);
        if (res != 0) {
            return res;
        }
    }
    return 0;
}

static void varlist_free(VarList *list) {
    for (size_t i = 0; i < list->size; ++i) {
        free(list->data[i].name);
    }
    free(list->data);
    list->data = NULL;
    list->size = 0;
    list->capacity = 0;
}

static Variable *varlist_find(const VarList *list, const char *name) {
    for (size_t i = 0; i < list->size; ++i) {
        if (strcmp(list->data[i].name, name) == 0) {
            return &list->data[i];
        }
    }
    return NULL;
}

static enum errors varlist_push(VarList *list, const char *name, long power, double value) {
    if (list->size == list->capacity) {
        size_t newcap = list->capacity == 0 ? 8 : list->capacity * 2;
        Variable *tmp = (Variable *)realloc(list->data, newcap * sizeof(Variable));
        if (tmp == NULL) {
            return MEMORY_ERROR;
        }
        list->data = tmp;
        list->capacity = newcap;
    }
    size_t len = strlen(name) + 1;
    char *copy = (char *)malloc(len);
    if (copy == NULL) {
        return MEMORY_ERROR;
    }
    memcpy(copy, name, len);
    list->data[list->size].name = copy;
    list->data[list->size].power = power;
    list->data[list->size].value = value;
    ++list->size;
    return OK;
}

static enum errors trie_collect(const TrieNode *node, char *buf, size_t depth, VarList *list) {
    if (node == NULL) {
        return OK;
    }
    if (node->power != 0) {
        buf[depth] = '\0';
        enum errors err = varlist_push(list, buf, node->power, 0.0);
        if (err != OK) return err;
    }
    for (int i = 0; i < ALPHABET_SIZE; ++i) {
        if (node->children[i] != NULL) {
            buf[depth] = index_char(i);
            enum errors err = trie_collect(node->children[i], buf, depth + 1, list);
            if (err != OK) return err;
        }
    }
    return OK;
}

static enum errors monomial_vars(const Monomial *m, VarList *list) {
    char buf[MAX_NAME + 1];
    list->data = NULL;
    list->size = 0;
    list->capacity = 0;
    enum errors err = trie_collect(m->vars, buf, 0, list);
    if (err != OK) {
        varlist_free(list);
    }
    return err;
}

static void poly_init(Polynomial *p) {
    p->head = NULL;
    p->tail = NULL;
    p->size = 0;
}

static void poly_remove(Polynomial *p, Monomial *m) {
    if (m->prev != NULL) m->prev->next = m->next;
    else p->head = m->next;
    if (m->next != NULL) m->next->prev = m->prev;
    else p->tail = m->prev;
    --p->size;
    trie_free(m->vars);
    free(m);
}

static void poly_clear(Polynomial *p) {
    while (p->head != NULL) {
        poly_remove(p, p->head);
    }
}

static int monomial_compare(long degree, const TrieNode *vars, const Monomial *m) {
    long other = trie_degree(m->vars);
    if (degree != other) {
        return degree > other ? -1 : 1;
    }
    return trie_compare(vars, m->vars);
}

static enum errors poly_insert(Polynomial *p, double coef, TrieNode *vars, double eps) {
    if (!isfinite(coef)) {
        trie_free(vars);
        return OVERFLOW_ERROR;
    }
    long degree = trie_degree(vars);
    Monomial *cur = p->head;
    int cmp = 1;
    while (cur != NULL && (cmp = monomial_compare(degree, vars, cur)) > 0) {
        cur = cur->next;
    }
    if (cur != NULL && cmp == 0) {
        trie_free(vars);
        cur->coef += coef;
        if (!isfinite(cur->coef)) {
            return OVERFLOW_ERROR;
        }
        if (fabs(cur->coef) < eps) {
            poly_remove(p, cur);
        }
        return OK;
    }
    if (fabs(coef) < eps) {
        trie_free(vars);
        return OK;
    }
    if (p->size >= MAX_TERMS) {
        trie_free(vars);
        return OVERFLOW_ERROR;
    }
    Monomial *m = (Monomial *)malloc(sizeof(Monomial));
    if (m == NULL) {
        trie_free(vars);
        return MEMORY_ERROR;
    }
    m->coef = coef;
    m->vars = vars;
    m->next = cur;
    m->prev = cur != NULL ? cur->prev : p->tail;
    if (m->prev != NULL) m->prev->next = m;
    else p->head = m;
    if (cur != NULL) cur->prev = m;
    else p->tail = m;
    ++p->size;
    return OK;
}

static enum errors poly_append_scaled(Polynomial *dst, const Polynomial *src, double factor, double eps) {
    for (const Monomial *m = src->head; m != NULL; m = m->next) {
        TrieNode *vars = NULL;
        enum errors err = trie_copy(m->vars, &vars);
        if (err != OK) return err;
        err = poly_insert(dst, m->coef * factor, vars, eps);
        if (err != OK) return err;
    }
    return OK;
}

static enum errors poly_sum(const Polynomial *a, const Polynomial *b, double sign, Polynomial *out, double eps) {
    enum errors err = poly_append_scaled(out, a, 1.0, eps);
    if (err != OK) return err;
    return poly_append_scaled(out, b, sign, eps);
}

static enum errors poly_mul(const Polynomial *a, const Polynomial *b, Polynomial *out, double eps) {
    for (const Monomial *x = a->head; x != NULL; x = x->next) {
        for (const Monomial *y = b->head; y != NULL; y = y->next) {
            VarList list;
            enum errors err = monomial_vars(y, &list);
            if (err != OK) return err;
            TrieNode *vars = NULL;
            err = trie_copy(x->vars, &vars);
            for (size_t i = 0; err == OK && i < list.size; ++i) {
                err = trie_add(&vars, list.data[i].name, list.data[i].power);
            }
            varlist_free(&list);
            if (err != OK) {
                trie_free(vars);
                return err;
            }
            err = poly_insert(out, x->coef * y->coef, vars, eps);
            if (err != OK) return err;
        }
    }
    return OK;
}

static enum errors poly_compose(const Polynomial *p, const Polynomial *q, Polynomial *out, double eps) {
    enum errors err = OK;
    for (const Monomial *m = p->head; err == OK && m != NULL; m = m->next) {
        Polynomial term;
        poly_init(&term);
        err = poly_insert(&term, m->coef, NULL, eps);
        long degree = trie_degree(m->vars);
        if (err == OK && degree > MAX_COMPOSE_POWER) {
            err = OVERFLOW_ERROR;
        }
        for (long i = 0; err == OK && i < degree; ++i) {
            Polynomial next;
            poly_init(&next);
            err = poly_mul(&term, q, &next, eps);
            poly_clear(&term);
            term = next;
        }
        if (err == OK) {
            err = poly_append_scaled(out, &term, 1.0, eps);
        }
        poly_clear(&term);
    }
    return err;
}

static enum errors poly_eval(const Polynomial *p, const VarList *point, double *result) {
    double sum = 0.0;
    for (const Monomial *m = p->head; m != NULL; m = m->next) {
        VarList list;
        enum errors err = monomial_vars(m, &list);
        if (err != OK) return err;
        double value = m->coef;
        for (size_t i = 0; i < list.size; ++i) {
            const Variable *v = varlist_find(point, list.data[i].name);
            if (v == NULL) {
                varlist_free(&list);
                return NOT_FOUND_ERROR;
            }
            value *= pow(v->value, (double)list.data[i].power);
        }
        varlist_free(&list);
        sum += value;
    }
    if (!isfinite(sum)) {
        return OVERFLOW_ERROR;
    }
    *result = sum;
    return OK;
}

static long trie_power(const TrieNode *node, const char *name) {
    while (node != NULL && *name != '\0') {
        node = node->children[char_index(*name++)];
    }
    return node != NULL ? node->power : 0;
}

static enum errors poly_shift(const Polynomial *p, const char *name, long delta, Polynomial *out, double eps) {
    if (delta != 1 && delta != -1) {
        return RANGE_ERROR;
    }
    for (const Monomial *m = p->head; m != NULL; m = m->next) {
        long power = trie_power(m->vars, name);
        if (delta < 0 && power == 0) {
            continue;
        }
        double coef = delta < 0 ? m->coef * (double)power : m->coef / (double)(power + 1);
        TrieNode *vars = NULL;
        enum errors err = trie_copy(m->vars, &vars);
        if (err != OK) return err;
        err = trie_add(&vars, name, delta);
        if (err != OK) {
            trie_free(vars);
            return err;
        }
        err = poly_insert(out, coef, vars, eps);
        if (err != OK) return err;
    }
    return OK;
}

static enum errors poly_gradient(const Polynomial *p, const VarList *point, VarList *grad, double eps) {
    grad->data = NULL;
    grad->size = 0;
    grad->capacity = 0;
    enum errors err = OK;
    for (const Monomial *m = p->head; err == OK && m != NULL; m = m->next) {
        VarList list;
        err = monomial_vars(m, &list);
        for (size_t i = 0; err == OK && i < list.size; ++i) {
            if (varlist_find(grad, list.data[i].name) == NULL) {
                err = varlist_push(grad, list.data[i].name, 0, 0.0);
            }
        }
        if (list.data != NULL) {
            varlist_free(&list);
        }
    }
    for (size_t i = 0; err == OK && i < grad->size; ++i) {
        Polynomial deriv;
        poly_init(&deriv);
        err = poly_shift(p, grad->data[i].name, -1, &deriv, eps);
        if (err == OK) {
            err = poly_eval(&deriv, point, &grad->data[i].value);
        }
        poly_clear(&deriv);
    }
    if (err != OK) {
        varlist_free(grad);
    }
    return err;
}

static void skip_spaces(const char **s) {
    while (isspace((unsigned char)**s)) {
        ++*s;
    }
}

static enum errors parse_name(const char **s, char *name) {
    skip_spaces(s);
    if (!isalpha((unsigned char)**s)) {
        return PARSE_ERROR;
    }
    size_t len = 0;
    while (isalnum((unsigned char)**s)) {
        if (len >= MAX_NAME) {
            return RANGE_ERROR;
        }
        name[len++] = (char)tolower((unsigned char)**s);
        ++*s;
    }
    name[len] = '\0';
    return OK;
}

static enum errors parse_number(const char **s, double *value) {
    char buf[64];
    size_t len = 0;
    int digits = 0;
    int dots = 0;
    double sign = 1.0;
    skip_spaces(s);
    if (**s == '-' || **s == '+') {
        sign = **s == '-' ? -1.0 : 1.0;
        ++*s;
        skip_spaces(s);
    }
    while (isdigit((unsigned char)**s) || **s == '.') {
        if (len + 1 >= sizeof(buf)) {
            return RANGE_ERROR;
        }
        if (**s == '.') ++dots;
        else ++digits;
        buf[len++] = *(*s)++;
    }
    buf[len] = '\0';
    if (digits == 0 || dots > 1) {
        return PARSE_ERROR;
    }
    *value = sign * strtod(buf, NULL);
    return isfinite(*value) ? OK : OVERFLOW_ERROR;
}

static enum errors parse_power(const char **s, long *power) {
    long sign = 1;
    long value = 0;
    skip_spaces(s);
    if (**s == '-') {
        sign = -1;
        ++*s;
        skip_spaces(s);
    }
    if (!isdigit((unsigned char)**s)) {
        return PARSE_ERROR;
    }
    while (isdigit((unsigned char)**s)) {
        value = value * 10 + (*(*s)++ - '0');
        if (value > MAX_POWER) {
            return OVERFLOW_ERROR;
        }
    }
    *power = sign * value;
    return OK;
}

static enum errors check_powers(const TrieNode *node) {
    if (node == NULL) {
        return OK;
    }
    if (node->power < 0) {
        return RANGE_ERROR;
    }
    for (int i = 0; i < ALPHABET_SIZE; ++i) {
        enum errors err = check_powers(node->children[i]);
        if (err != OK) return err;
    }
    return OK;
}

static enum errors parse_factor(const char **s, double *coef, TrieNode **vars) {
    skip_spaces(s);
    if (isalpha((unsigned char)**s)) {
        char name[MAX_NAME + 1];
        long power = 1;
        enum errors err = parse_name(s, name);
        if (err != OK) return err;
        skip_spaces(s);
        if (**s == '^') {
            ++*s;
            err = parse_power(s, &power);
            if (err != OK) return err;
        }
        return trie_add(vars, name, power);
    }
    double value = 0.0;
    enum errors err = parse_number(s, &value);
    if (err != OK) return err;
    *coef *= value;
    return OK;
}

static enum errors parse_monomial(const char **s, double sign, Polynomial *p, double eps) {
    double coef = sign;
    TrieNode *vars = NULL;
    enum errors err = OK;
    skip_spaces(s);
    if (**s == '_') {
        ++*s;
    }
    for (;;) {
        skip_spaces(s);
        int is_number = isdigit((unsigned char)**s) || **s == '.' || **s == '-';
        err = parse_factor(s, &coef, &vars);
        if (err != OK) break;
        skip_spaces(s);
        if (**s == '*' || **s == '_') {
            ++*s;
        } else if (!(is_number && isalpha((unsigned char)**s))) {
            break;
        }
    }
    if (err == OK) {
        err = check_powers(vars);
    }
    if (err != OK) {
        trie_free(vars);
        return err;
    }
    return poly_insert(p, coef, vars, eps);
}

static enum errors parse_polynomial(const char *s, Polynomial *p, double eps) {
    double sign = 1.0;
    skip_spaces(&s);
    if (*s == '+' || *s == '-') {
        sign = *s++ == '-' ? -1.0 : 1.0;
    }
    for (;;) {
        enum errors err = parse_monomial(&s, sign, p, eps);
        if (err != OK) return err;
        skip_spaces(&s);
        if (*s == '\0') {
            return OK;
        }
        if (*s != '+' && *s != '-') {
            return PARSE_ERROR;
        }
        sign = *s++ == '-' ? -1.0 : 1.0;
    }
}

static enum errors parse_point(const char *s, VarList *point) {
    skip_spaces(&s);
    if (*s++ != '{') {
        return PARSE_ERROR;
    }
    skip_spaces(&s);
    while (*s != '}') {
        char name[MAX_NAME + 1];
        double value = 0.0;
        enum errors err = parse_name(&s, name);
        if (err != OK) return err;
        skip_spaces(&s);
        if (*s++ != ':') return PARSE_ERROR;
        err = parse_number(&s, &value);
        if (err != OK) return err;
        if (varlist_find(point, name) != NULL) return DUPLICATE_ERROR;
        err = varlist_push(point, name, 0, value);
        if (err != OK) return err;
        skip_spaces(&s);
        if (*s == ',') {
            ++s;
            skip_spaces(&s);
            if (*s == '}') return PARSE_ERROR;
        } else if (*s != '}') {
            return PARSE_ERROR;
        }
    }
    ++s;
    skip_spaces(&s);
    return *s == '\0' ? OK : PARSE_ERROR;
}

static command parse_command(const char *name) {
    static const char *const names[] = {
        "Add", "Sub", "Mult", "Eval", "PartDeriv", "Cmps", "Grad", "Integ"
    };
    for (int i = 0; i < (int)CMD_UNKNOWN; ++i) {
        if (strcmp(name, names[i]) == 0) {
            return (command)i;
        }
    }
    return CMD_UNKNOWN;
}

static enum errors split_instruction(char *text, command *cmd, char **args, size_t *count) {
    while (isspace((unsigned char)*text)) ++text;
    char *open = strchr(text, '(');
    size_t len = strlen(text);
    while (len > 0 && isspace((unsigned char)text[len - 1])) --len;
    if (open == NULL || len == 0 || text[len - 1] != ')') {
        return PARSE_ERROR;
    }
    text[len - 1] = '\0';
    *open = '\0';
    char *end = open;
    while (end > text && isspace((unsigned char)end[-1])) --end;
    *end = '\0';
    *cmd = parse_command(text);
    if (*cmd == CMD_UNKNOWN) {
        return INPUT_ERROR;
    }
    int depth = 0;
    *count = 0;
    args[(*count)++] = open + 1;
    for (char *p = open + 1; *p != '\0'; ++p) {
        if (*p == '{') ++depth;
        else if (*p == '}') --depth;
        else if (*p == ',' && depth == 0) {
            if (*count == MAX_ARGS) return PARSE_ERROR;
            *p = '\0';
            args[(*count)++] = p + 1;
        }
    }
    return depth == 0 ? OK : PARSE_ERROR;
}

static enum errors write_polynomial(FILE *f, const Polynomial *p, double eps) {
    if (p->head == NULL) {
        return fprintf(f, "0\n") < 0 ? FILE_ERROR : OK;
    }
    for (const Monomial *m = p->head; m != NULL; m = m->next) {
        VarList list;
        enum errors err = monomial_vars(m, &list);
        if (err != OK) return err;
        double abs_coef = fabs(m->coef);
        if (m->coef < 0) fprintf(f, "-");
        else if (m != p->head) fprintf(f, "+");
        if (list.size == 0) {
            fprintf(f, "%.10g", abs_coef);
        } else if (fabs(abs_coef - 1.0) >= eps) {
            fprintf(f, "%.10g*", abs_coef);
        }
        for (size_t i = 0; i < list.size; ++i) {
            fprintf(f, "%s%s", i > 0 ? "_" : "", list.data[i].name);
            if (list.data[i].power != 1) {
                fprintf(f, "^%ld", list.data[i].power);
            }
        }
        varlist_free(&list);
    }
    fprintf(f, "\n");
    return ferror(f) ? FILE_ERROR : OK;
}

static void write_gradient(const VarList *grad) {
    printf("Градиент: {");
    for (size_t i = 0; i < grad->size; ++i) {
        printf("%s%s: %.10g", i > 0 ? ", " : "", grad->data[i].name, grad->data[i].value);
    }
    printf("}\n");
}

static enum errors apply_binary(command cmd, const Polynomial *a, const Polynomial *b, Polynomial *out, double eps) {
    switch (cmd) {
        case CMD_ADD: return poly_sum(a, b, 1.0, out, eps);
        case CMD_SUB: return poly_sum(a, b, -1.0, out, eps);
        case CMD_MULT: return poly_mul(a, b, out, eps);
        case CMD_CMPS: return poly_compose(a, b, out, eps);
        default: return INPUT_ERROR;
    }
}

static enum errors apply_point(command cmd, const Polynomial *a, const char *text,
                               Polynomial *out, int *changed, double eps) {
    VarList point = {NULL, 0, 0};
    enum errors err = parse_point(text, &point);
    if (err == OK && cmd == CMD_EVAL) {
        double value = 0.0;
        err = poly_eval(a, &point, &value);
        if (err == OK) {
            err = poly_insert(out, value, NULL, eps);
        }
    } else if (err == OK) {
        VarList grad;
        err = poly_gradient(a, &point, &grad, eps);
        if (err == OK) {
            write_gradient(&grad);
            varlist_free(&grad);
            *changed = 0;
        }
    }
    varlist_free(&point);
    return err;
}

static enum errors apply_variable(command cmd, const Polynomial *a, const char *text,
                                  Polynomial *out, double eps) {
    char name[MAX_NAME + 1];
    enum errors err = parse_name(&text, name);
    if (err != OK) return err;
    skip_spaces(&text);
    if (*text != '\0') return PARSE_ERROR;
    return poly_shift(a, name, cmd == CMD_DERIV ? -1 : 1, out, eps);
}

static enum errors execute_instruction(char *text, Polynomial *acc, double eps) {
    command cmd;
    char *args[MAX_ARGS];
    size_t count = 0;
    enum errors err = split_instruction(text, &cmd, args, &count);
    if (err != OK) return err;

    Polynomial first;
    Polynomial second;
    Polynomial result;
    poly_init(&first);
    poly_init(&second);
    poly_init(&result);
    const Polynomial *a = acc;
    const char *last = args[count - 1];
    int changed = 1;

    if (count == 2) {
        err = parse_polynomial(args[0], &first, eps);
        a = &first;
    }
    if (err == OK) {
        switch (cmd) {
            case CMD_ADD:
            case CMD_SUB:
            case CMD_MULT:
            case CMD_CMPS:
                err = parse_polynomial(last, &second, eps);
                if (err == OK) err = apply_binary(cmd, a, &second, &result, eps);
                break;
            case CMD_EVAL:
            case CMD_GRAD:
                err = apply_point(cmd, a, last, &result, &changed, eps);
                break;
            case CMD_DERIV:
            case CMD_INTEG:
                err = apply_variable(cmd, a, last, &result, eps);
                break;
            default:
                err = INPUT_ERROR;
        }
    }
    poly_clear(&first);
    poly_clear(&second);
    if (err == OK && changed) {
        poly_clear(acc);
        *acc = result;
    } else {
        poly_clear(&result);
    }
    return err;
}

static enum errors read_file(const char *path, char **out) {
    if (path == NULL || out == NULL) {
        return INPUT_ERROR;
    }
    FILE *f = fopen(path, "r");
    if (f == NULL) {
        return FILE_ERROR;
    }
    size_t size = 0;
    size_t capacity = 256;
    char *buf = (char *)malloc(capacity);
    enum errors err = buf == NULL ? MEMORY_ERROR : OK;
    int c;
    while (err == OK && (c = fgetc(f)) != EOF) {
        if (c == '\0') {
            err = PARSE_ERROR;
            break;
        }
        if (size + 1 == capacity) {
            char *tmp = (char *)realloc(buf, capacity * 2);
            if (tmp == NULL) {
                err = MEMORY_ERROR;
                break;
            }
            buf = tmp;
            capacity *= 2;
        }
        buf[size++] = (char)c;
    }
    if (err == OK && ferror(f)) {
        err = FILE_ERROR;
    }
    fclose(f);
    if (err != OK) {
        free(buf);
        return err;
    }
    buf[size] = '\0';
    *out = buf;
    return OK;
}

static enum errors strip_comments(char *text) {
    size_t depth = 0;
    int line_comment = 0;
    for (char *p = text; *p != '\0'; ++p) {
        if (line_comment) {
            if (*p == '\n') line_comment = 0;
            else *p = ' ';
        } else if (*p == '[') {
            ++depth;
            *p = ' ';
        } else if (*p == ']') {
            if (depth == 0) return PARSE_ERROR;
            --depth;
            *p = ' ';
        } else if (depth > 0) {
            *p = ' ';
        } else if (*p == '%') {
            line_comment = 1;
            *p = ' ';
        }
    }
    return depth == 0 ? OK : PARSE_ERROR;
}

static const char *error_text(enum errors err) {
    switch (err) {
        case OK: return "успех";
        case FILE_ERROR: return "ошибка работы с файлом";
        case PARSE_ERROR: return "синтаксическая ошибка";
        case RANGE_ERROR: return "отрицательная степень или слишком длинное имя";
        case MEMORY_ERROR: return "нет памяти";
        case INPUT_ERROR: return "неизвестная команда или некорректные данные";
        case NOT_FOUND_ERROR: return "не задано значение переменной";
        case DUPLICATE_ERROR: return "переменная задана дважды";
        case OVERFLOW_ERROR: return "переполнение или слишком большой результат";
        default: return "неизвестная ошибка";
    }
}

static void write_statement(FILE *f, const char *s) {
    int space = 0;
    for (; *s != '\0'; ++s) {
        if (isspace((unsigned char)*s)) {
            space = 1;
        } else {
            if (space) fputc(' ', f);
            space = 0;
            fputc(*s, f);
        }
    }
    fputc('\n', f);
}

static enum errors run_interpreter(char *text, double eps) {
    Polynomial acc;
    poly_init(&acc);
    enum errors result = OK;
    size_t number = 0;
    char *start = text;
    while (result == OK) {
        while (isspace((unsigned char)*start)) ++start;
        if (*start == '\0') break;
        char *end = strchr(start, ';');
        ++number;
        if (end == NULL) {
            printf("[%lu] Ошибка: нет ';' после инструкции\n", (unsigned long)number);
            break;
        }
        *end = '\0';
        printf("[%lu] ", (unsigned long)number);
        write_statement(stdout, start);
        enum errors err = execute_instruction(start, &acc, eps);
        if (err != OK) {
            printf("Ошибка: %s\n", error_text(err));
        }
        if (err == MEMORY_ERROR) {
            result = err;
        } else {
            printf("Сумматор: ");
            result = write_polynomial(stdout, &acc, eps);
        }
        start = end + 1;
    }
    poly_clear(&acc);
    return result;
}

int main(int argc, char *argv[]) {
    if (argc != 2) {
        fprintf(stderr, "Использование: %s <файл инструкций>\n", argv[0]);
        return ARGC_ERROR;
    }
    char *text = NULL;
    enum errors err = read_file(argv[1], &text);
    if (err == OK) {
        err = strip_comments(text);
    }
    if (err == OK) {
        err = run_interpreter(text, EPS);
    }
    free(text);
    if (err != OK) {
        fprintf(stderr, "Ошибка: %s\n", error_text(err));
    }
    return err;
}
