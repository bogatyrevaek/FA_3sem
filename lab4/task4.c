#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <stdint.h>

#define VAR_COUNT 26
#define MIN_BASE 2
#define MAX_BASE 36
#define VALUE_BITS 32

enum errors {
    OK = 0,
    ARGC_ERROR,
    FILE_ERROR,
    PARSE_ERROR,
    RANGE_ERROR,
    MEMORY_ERROR,
    INPUT_ERROR,
    UNDEFINED_ERROR
};

typedef enum operation {
    OP_OR,
    OP_AND,
    OP_IMPL,
    OP_RIMPL,
    OP_EQUIV,
    OP_XOR,
    OP_COIMPL,
    OP_NAND,
    OP_NOR,
    OP_NOT,
    OP_READ,
    OP_WRITE
} operation;

typedef struct Instruction {
    operation op;
    int target;
    int left;
    int right;
    int base;
} Instruction;

typedef struct State {
    uint32_t values[VAR_COUNT];
    int defined[VAR_COUNT];
} State;

static void skip_spaces(const char **s) {
    while (isspace((unsigned char)**s)) {
        ++*s;
    }
}

static int match(const char **s, const char *token) {
    skip_spaces(s);
    const char *p = *s;
    while (*token != '\0') {
        if (tolower((unsigned char)*p) != *token) {
            return 0;
        }
        ++p;
        ++token;
    }
    *s = p;
    return 1;
}

static enum errors parse_variable(const char **s, int *index) {
    skip_spaces(s);
    if (!isalpha((unsigned char)**s) || isalnum((unsigned char)(*s)[1])) {
        return PARSE_ERROR;
    }
    *index = toupper((unsigned char)**s) - 'A';
    ++*s;
    return OK;
}

static enum errors parse_base(const char **s, int *base) {
    int value = 0;
    skip_spaces(s);
    if (!isdigit((unsigned char)**s)) {
        return PARSE_ERROR;
    }
    while (isdigit((unsigned char)**s)) {
        value = value * 10 + (*(*s)++ - '0');
        if (value > MAX_BASE) {
            return RANGE_ERROR;
        }
    }
    if (value < MIN_BASE) {
        return RANGE_ERROR;
    }
    *base = value;
    return OK;
}

static enum errors parse_call(const char **s, Instruction *out) {
    if (!match(s, "(")) return PARSE_ERROR;
    enum errors err = parse_variable(s, &out->target);
    if (err != OK) return err;
    if (!match(s, ",")) return PARSE_ERROR;
    err = parse_base(s, &out->base);
    if (err != OK) return err;
    return match(s, ")") ? OK : PARSE_ERROR;
}

static enum errors parse_operator(const char **s, operation *op) {
    static const char *const tokens[] = {"->", "<-", "<>", "+>", "+", "&", "~", "?", "!"};
    static const operation ops[] = {
        OP_IMPL, OP_RIMPL, OP_XOR, OP_COIMPL, OP_OR, OP_AND, OP_EQUIV, OP_NAND, OP_NOR
    };
    for (size_t i = 0; i < sizeof(ops) / sizeof(ops[0]); ++i) {
        if (match(s, tokens[i])) {
            *op = ops[i];
            return OK;
        }
    }
    return PARSE_ERROR;
}

static enum errors parse_instruction(const char *s, Instruction *out) {
    if (s == NULL || out == NULL) {
        return INPUT_ERROR;
    }
    enum errors err = OK;
    const char *start = s;
    if (match(&s, "read") && match(&s, "(")) {
        --s;
        out->op = OP_READ;
        err = parse_call(&s, out);
    } else {
        s = start;
        if (match(&s, "write") && match(&s, "(")) {
            --s;
            out->op = OP_WRITE;
            err = parse_call(&s, out);
        } else {
            s = start;
            err = parse_variable(&s, &out->target);
            if (err != OK) return err;
            if (!match(&s, ":=")) return PARSE_ERROR;
            if (match(&s, "\\")) {
                out->op = OP_NOT;
                err = parse_variable(&s, &out->left);
            } else {
                err = parse_variable(&s, &out->left);
                if (err == OK) err = parse_operator(&s, &out->op);
                if (err == OK) err = parse_variable(&s, &out->right);
            }
        }
    }
    if (err != OK) return err;
    skip_spaces(&s);
    return *s == '\0' ? OK : PARSE_ERROR;
}

static enum errors calculate(operation op, uint32_t a, uint32_t b, uint32_t *result) {
    switch (op) {
        case OP_OR: *result = a | b; break;
        case OP_AND: *result = a & b; break;
        case OP_IMPL: *result = ~a | b; break;
        case OP_RIMPL: *result = a | ~b; break;
        case OP_EQUIV: *result = ~(a ^ b); break;
        case OP_XOR: *result = a ^ b; break;
        case OP_COIMPL: *result = a & ~b; break;
        case OP_NAND: *result = ~(a & b); break;
        case OP_NOR: *result = ~(a | b); break;
        case OP_NOT: *result = ~a; break;
        default: return INPUT_ERROR;
    }
    return OK;
}

static enum errors parse_value(const char *s, int base, uint32_t *value) {
    uint32_t result = 0;
    size_t digits = 0;
    skip_spaces(&s);
    for (; isalnum((unsigned char)*s); ++s, ++digits) {
        int d = isdigit((unsigned char)*s) ? *s - '0' : toupper((unsigned char)*s) - 'A' + 10;
        if (d >= base) {
            return INPUT_ERROR;
        }
        if (result > (UINT32_MAX - (uint32_t)d) / (uint32_t)base) {
            return RANGE_ERROR;
        }
        result = result * (uint32_t)base + (uint32_t)d;
    }
    skip_spaces(&s);
    if (digits == 0 || *s != '\0') {
        return INPUT_ERROR;
    }
    *value = result;
    return OK;
}

static enum errors to_base(uint32_t value, int base, char *out, size_t size) {
    if (base < MIN_BASE || base > MAX_BASE || size < VALUE_BITS + 1) {
        return RANGE_ERROR;
    }
    char tmp[VALUE_BITS];
    size_t len = 0;
    do {
        tmp[len++] = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ"[value % (uint32_t)base];
        value /= (uint32_t)base;
    } while (value != 0);
    for (size_t i = 0; i < len; ++i) {
        out[i] = tmp[len - 1 - i];
    }
    out[len] = '\0';
    return OK;
}

static enum errors read_value(int variable, int base, uint32_t *value) {
    char buf[128];
    printf("Введите %c (основание %d): ", 'A' + variable, base);
    fflush(stdout);
    if (fgets(buf, sizeof(buf), stdin) == NULL) {
        return INPUT_ERROR;
    }
    if (strchr(buf, '\n') == NULL && !feof(stdin)) {
        int c;
        while ((c = getchar()) != '\n' && c != EOF) { }
        return INPUT_ERROR;
    }
    return parse_value(buf, base, value);
}

static enum errors write_value(int variable, int base, uint32_t value) {
    char buf[VALUE_BITS + 1];
    enum errors err = to_base(value, base, buf, sizeof(buf));
    if (err != OK) return err;
    return printf("%c = %s (основание %d)\n", 'A' + variable, buf, base) < 0 ? FILE_ERROR : OK;
}

static enum errors execute_instruction(const Instruction *in, State *state) {
    uint32_t value = 0;
    enum errors err = OK;
    if (in->op == OP_READ) {
        err = read_value(in->target, in->base, &value);
    } else if (in->op == OP_WRITE) {
        if (!state->defined[in->target]) return UNDEFINED_ERROR;
        return write_value(in->target, in->base, state->values[in->target]);
    } else {
        if (!state->defined[in->left] || (in->op != OP_NOT && !state->defined[in->right])) {
            return UNDEFINED_ERROR;
        }
        uint32_t right = in->op == OP_NOT ? 0 : state->values[in->right];
        err = calculate(in->op, state->values[in->left], right, &value);
    }
    if (err != OK) return err;
    state->values[in->target] = value;
    state->defined[in->target] = 1;
    return OK;
}

static enum errors write_state(FILE *f, const char *title, const State *state) {
    int empty = 1;
    fprintf(f, "    %s:", title);
    for (int i = 0; i < VAR_COUNT; ++i) {
        if (state->defined[i]) {
            fprintf(f, " %c=%lu", 'A' + i, (unsigned long)state->values[i]);
            empty = 0;
        }
    }
    fprintf(f, "%s\n", empty ? " нет переменных" : "");
    return ferror(f) ? FILE_ERROR : OK;
}

static const char *error_text(enum errors err) {
    switch (err) {
        case OK: return "успешно";
        case ARGC_ERROR: return "неверные аргументы";
        case FILE_ERROR: return "ошибка работы с файлом";
        case PARSE_ERROR: return "синтаксическая ошибка";
        case RANGE_ERROR: return "ошибка выполнения: значение или основание вне диапазона";
        case MEMORY_ERROR: return "нет памяти";
        case INPUT_ERROR: return "ошибка выполнения: некорректный ввод";
        case UNDEFINED_ERROR: return "семантическая ошибка: переменная не инициализирована";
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
        if (*p == '\n') {
            line_comment = 0;
        } else if (line_comment) {
            *p = ' ';
        } else if (*p == '{') {
            ++depth;
            *p = ' ';
        } else if (*p == '}') {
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

static enum errors run_interpreter(char *text, FILE *trace) {
    State state = {{0}, {0}};
    size_t number = 0;
    size_t line = 1;
    char *start = text;
    for (;;) {
        while (isspace((unsigned char)*start)) {
            if (*start++ == '\n') ++line;
        }
        if (*start == '\0') {
            return OK;
        }
        char *end = strchr(start, ';');
        if (end != NULL) {
            *end = '\0';
        }
        ++number;
        fprintf(trace, "[%lu] строка %lu: ", (unsigned long)number, (unsigned long)line);
        write_statement(trace, start);
        fprintf(trace, "\n");
        enum errors err = write_state(trace, "до", &state);
        if (err != OK) return err;

        Instruction in = {OP_OR, 0, 0, 0, 0};
        err = end == NULL ? PARSE_ERROR : parse_instruction(start, &in);
        if (err == OK) {
            err = execute_instruction(&in, &state);
        }
        fprintf(trace, "    результат: %s\n", error_text(err));
        err = write_state(trace, "после", &state);
        if (err != OK) return err;
        if (end == NULL) {
            return OK;
        }
        for (const char *p = start; p < end; ++p) {
            if (*p == '\n') ++line;
        }
        start = end + 1;
    }
}

static enum errors parse_arguments(int argc, char *argv[], const char **input, const char **trace) {
    *input = NULL;
    *trace = NULL;
    if (argc != 2 && argc != 4) {
        return ARGC_ERROR;
    }
    for (int i = 1; i < argc; ++i) {
        if (strcmp(argv[i], "/trace") == 0) {
            if (*trace != NULL || i + 1 >= argc) return ARGC_ERROR;
            *trace = argv[++i];
        } else {
            if (*input != NULL) return ARGC_ERROR;
            *input = argv[i];
        }
    }
    if (*input == NULL || (argc == 4 && *trace == NULL)) {
        return ARGC_ERROR;
    }
    if (*trace != NULL && strcmp(*input, *trace) == 0) {
        return ARGC_ERROR;
    }
    return OK;
}

int main(int argc, char *argv[]) {
    const char *input = NULL;
    const char *trace_path = NULL;
    if (parse_arguments(argc, argv, &input, &trace_path) != OK) {
        fprintf(stderr, "Использование: %s <файл инструкций> [/trace <файл трассировки>]\n", argv[0]);
        return ARGC_ERROR;
    }
    char *text = NULL;
    enum errors err = read_file(input, &text);
    if (err == OK) {
        err = strip_comments(text);
    }
    FILE *trace = stdout;
    if (err == OK && trace_path != NULL) {
        trace = fopen(trace_path, "w");
        if (trace == NULL) {
            err = FILE_ERROR;
        }
    }
    if (err == OK) {
        err = run_interpreter(text, trace);
    }
    if (trace != NULL && trace != stdout && fclose(trace) != 0) {
        err = FILE_ERROR;
    }
    free(text);
    if (err != OK) {
        fprintf(stderr, "Ошибка: %s\n", error_text(err));
    }
    return err;
}
