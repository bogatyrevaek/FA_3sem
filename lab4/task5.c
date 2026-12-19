#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <limits.h>
#include <time.h>

#define MAX_TOKENS 10000
#define MAX_NAME 64
#define MAX_TABLE_VARS 16
#define RANDOM_NAME_LEN 12
#define NAME_ATTEMPTS 100

enum errors {
    OK = 0,
    ARGC_ERROR,
    FILE_ERROR,
    PARSE_ERROR,
    RANGE_ERROR,
    MEMORY_ERROR,
    INPUT_ERROR,
    BRACKET_ERROR,
    DIVISION_ERROR,
    OVERFLOW_ERROR,
    END_OF_FILE
};

typedef enum token_type {
    TOKEN_NUMBER,
    TOKEN_VARIABLE,
    TOKEN_OPERATOR,
    TOKEN_LEFT,
    TOKEN_RIGHT
} token_type;

typedef enum operation {
    OP_NONE,
    OP_ADD,
    OP_SUB,
    OP_MUL,
    OP_DIV,
    OP_MOD,
    OP_POW,
    OP_NEG,
    OP_NOT,
    OP_AND,
    OP_NAND,
    OP_NOR,
    OP_COIMPL,
    OP_OR,
    OP_IMPL,
    OP_XOR,
    OP_EQUIV
} operation;

typedef enum run_mode {
    MODE_CALCULATE,
    MODE_TABLE
} run_mode;

typedef struct Token {
    token_type type;
    operation op;
    long long number;
    size_t variable;
} Token;

typedef struct Variable {
    char name[MAX_NAME + 1];
    long long value;
} Variable;

typedef struct Expression {
    Token *tokens;
    size_t size;
    size_t capacity;
    Variable *variables;
    size_t var_count;
    size_t var_capacity;
} Expression;

typedef struct Node {
    const Token *token;
    struct Node *left;
    struct Node *right;
} Node;

typedef union StackItem {
    long long number;
    const Token *token;
    Node *node;
    char symbol;
} StackItem;

typedef struct StackNode {
    StackItem item;
    struct StackNode *next;
} StackNode;

typedef struct Stack {
    StackNode *top;
    size_t size;
} Stack;

static void stack_init(Stack *stack) {
    stack->top = NULL;
    stack->size = 0;
}

static enum errors stack_push(Stack *stack, StackItem item) {
    StackNode *node = (StackNode *)malloc(sizeof(StackNode));
    if (node == NULL) {
        return MEMORY_ERROR;
    }
    node->item = item;
    node->next = stack->top;
    stack->top = node;
    ++stack->size;
    return OK;
}

static enum errors stack_pop(Stack *stack, StackItem *item) {
    if (stack->top == NULL) {
        return PARSE_ERROR;
    }
    StackNode *node = stack->top;
    if (item != NULL) {
        *item = node->item;
    }
    stack->top = node->next;
    --stack->size;
    free(node);
    return OK;
}

static void stack_clear(Stack *stack) {
    while (stack->top != NULL) {
        stack_pop(stack, NULL);
    }
}

static void expression_free(Expression *expr) {
    free(expr->tokens);
    free(expr->variables);
    memset(expr, 0, sizeof(*expr));
}

static enum errors add_token(Expression *expr, token_type type, operation op, long long number, size_t variable) {
    if (expr->size >= MAX_TOKENS) {
        return RANGE_ERROR;
    }
    if (expr->size == expr->capacity) {
        size_t newcap = expr->capacity == 0 ? 16 : expr->capacity * 2;
        Token *tmp = (Token *)realloc(expr->tokens, newcap * sizeof(Token));
        if (tmp == NULL) {
            return MEMORY_ERROR;
        }
        expr->tokens = tmp;
        expr->capacity = newcap;
    }
    Token *t = &expr->tokens[expr->size++];
    t->type = type;
    t->op = op;
    t->number = number;
    t->variable = variable;
    return OK;
}

static enum errors add_variable(Expression *expr, const char *name, size_t *index) {
    for (size_t i = 0; i < expr->var_count; ++i) {
        if (strcmp(expr->variables[i].name, name) == 0) {
            *index = i;
            return OK;
        }
    }
    if (expr->var_count == expr->var_capacity) {
        size_t newcap = expr->var_capacity == 0 ? 8 : expr->var_capacity * 2;
        Variable *tmp = (Variable *)realloc(expr->variables, newcap * sizeof(Variable));
        if (tmp == NULL) {
            return MEMORY_ERROR;
        }
        expr->variables = tmp;
        expr->var_capacity = newcap;
    }
    strcpy(expr->variables[expr->var_count].name, name);
    expr->variables[expr->var_count].value = 0;
    *index = expr->var_count++;
    return OK;
}

static enum errors check_brackets(const char *s) {
    Stack stack;
    stack_init(&stack);
    enum errors err = OK;
    for (; err == OK && *s != '\0'; ++s) {
        if (*s == '(') {
            StackItem item;
            item.symbol = *s;
            err = stack_push(&stack, item);
        } else if (*s == ')') {
            if (stack_pop(&stack, NULL) != OK) {
                err = BRACKET_ERROR;
            }
        }
    }
    if (err == OK && stack.size != 0) {
        err = BRACKET_ERROR;
    }
    stack_clear(&stack);
    return err;
}

static int is_operand_end(const Expression *expr) {
    if (expr->size == 0) {
        return 0;
    }
    token_type type = expr->tokens[expr->size - 1].type;
    return type == TOKEN_NUMBER || type == TOKEN_VARIABLE || type == TOKEN_RIGHT;
}

static enum errors tokenize_arithmetic(const char *s, Expression *expr) {
    enum errors err = OK;
    while (err == OK && *s != '\0') {
        if (isspace((unsigned char)*s)) {
            ++s;
        } else if (isdigit((unsigned char)*s)) {
            long long value = 0;
            while (isdigit((unsigned char)*s)) {
                int d = *s++ - '0';
                if (value > (LLONG_MAX - d) / 10) return OVERFLOW_ERROR;
                value = value * 10 + d;
            }
            err = add_token(expr, TOKEN_NUMBER, OP_NONE, value, 0);
        } else if (isalpha((unsigned char)*s)) {
            char name[MAX_NAME + 1];
            size_t len = 0;
            size_t index = 0;
            while (isalnum((unsigned char)*s)) {
                if (len >= MAX_NAME) return RANGE_ERROR;
                name[len++] = *s++;
            }
            name[len] = '\0';
            err = add_variable(expr, name, &index);
            if (err == OK) err = add_token(expr, TOKEN_VARIABLE, OP_NONE, 0, index);
        } else {
            token_type type = TOKEN_OPERATOR;
            operation op = OP_NONE;
            switch (*s) {
                case '+': op = OP_ADD; break;
                case '-': op = is_operand_end(expr) ? OP_SUB : OP_NEG; break;
                case '*': op = OP_MUL; break;
                case '/': op = OP_DIV; break;
                case '%': op = OP_MOD; break;
                case '^': op = OP_POW; break;
                case '(': type = TOKEN_LEFT; break;
                case ')': type = TOKEN_RIGHT; break;
                default: return PARSE_ERROR;
            }
            ++s;
            err = add_token(expr, type, op, 0, 0);
        }
    }
    return err;
}

static enum errors tokenize_boolean(const char *s, Expression *expr) {
    static const char *const tokens[] = {"->", "+>", "<>", "~", "&", "?", "!", "|", "=", "(", ")"};
    static const operation ops[] = {
        OP_IMPL, OP_COIMPL, OP_XOR, OP_NOT, OP_AND, OP_NAND, OP_NOR, OP_OR, OP_EQUIV, OP_NONE, OP_NONE
    };
    enum errors err = OK;
    while (err == OK && *s != '\0') {
        if (isspace((unsigned char)*s)) {
            ++s;
        } else if (*s == '0' || *s == '1') {
            err = add_token(expr, TOKEN_NUMBER, OP_NONE, *s++ - '0', 0);
        } else if (isalpha((unsigned char)*s)) {
            char name[2] = {*s++, '\0'};
            size_t index = 0;
            if (isalnum((unsigned char)*s)) return PARSE_ERROR;
            err = add_variable(expr, name, &index);
            if (err == OK) err = add_token(expr, TOKEN_VARIABLE, OP_NONE, 0, index);
        } else {
            size_t i = 0;
            size_t count = sizeof(ops) / sizeof(ops[0]);
            while (i < count && strncmp(s, tokens[i], strlen(tokens[i])) != 0) ++i;
            if (i == count) return PARSE_ERROR;
            token_type type = TOKEN_OPERATOR;
            if (*s == '(') type = TOKEN_LEFT;
            else if (*s == ')') type = TOKEN_RIGHT;
            s += strlen(tokens[i]);
            err = add_token(expr, type, ops[i], 0, 0);
        }
    }
    return err;
}

static int is_unary(operation op) {
    return op == OP_NEG || op == OP_NOT;
}

static int priority(operation op) {
    switch (op) {
        case OP_POW: return 4;
        case OP_NEG:
        case OP_NOT: return 3;
        case OP_MUL:
        case OP_DIV:
        case OP_MOD:
        case OP_AND:
        case OP_NAND:
        case OP_NOR:
        case OP_COIMPL: return 2;
        default: return 1;
    }
}

static enum errors check_syntax(const Expression *expr) {
    int need_operand = 1;
    for (size_t i = 0; i < expr->size; ++i) {
        const Token *t = &expr->tokens[i];
        if (need_operand) {
            if (t->type == TOKEN_NUMBER || t->type == TOKEN_VARIABLE) {
                need_operand = 0;
            } else if (!(t->type == TOKEN_LEFT || (t->type == TOKEN_OPERATOR && is_unary(t->op)))) {
                return PARSE_ERROR;
            }
        } else {
            if (t->type == TOKEN_OPERATOR && !is_unary(t->op)) {
                need_operand = 1;
            } else if (t->type != TOKEN_RIGHT) {
                return PARSE_ERROR;
            }
        }
    }
    return need_operand ? PARSE_ERROR : OK;
}

static enum errors to_rpn(const Expression *expr, const Token ***rpn, size_t *size) {
    const Token **out = (const Token **)malloc(expr->size * sizeof(*out));
    if (out == NULL) {
        return MEMORY_ERROR;
    }
    Stack stack;
    stack_init(&stack);
    size_t n = 0;
    enum errors err = OK;
    for (size_t i = 0; err == OK && i < expr->size; ++i) {
        const Token *t = &expr->tokens[i];
        StackItem item;
        item.token = t;
        if (t->type == TOKEN_NUMBER || t->type == TOKEN_VARIABLE) {
            out[n++] = t;
        } else if (t->type == TOKEN_LEFT) {
            err = stack_push(&stack, item);
        } else if (t->type == TOKEN_RIGHT) {
            StackItem top;
            for (;;) {
                err = stack_pop(&stack, &top);
                if (err != OK || top.token->type == TOKEN_LEFT) break;
                out[n++] = top.token;
            }
        } else {
            while (!is_unary(t->op) && stack.top != NULL && stack.top->item.token->type == TOKEN_OPERATOR) {
                int top = priority(stack.top->item.token->op);
                int cur = priority(t->op);
                if (top < cur || (top == cur && t->op == OP_POW)) break;
                StackItem popped;
                stack_pop(&stack, &popped);
                out[n++] = popped.token;
            }
            err = stack_push(&stack, item);
        }
    }
    while (err == OK && stack.top != NULL) {
        StackItem top;
        stack_pop(&stack, &top);
        out[n++] = top.token;
    }
    stack_clear(&stack);
    if (err != OK) {
        free(out);
        return err;
    }
    *rpn = out;
    *size = n;
    return OK;
}

static void tree_free(Node *node) {
    if (node == NULL) {
        return;
    }
    tree_free(node->left);
    tree_free(node->right);
    free(node);
}

static enum errors build_tree(const Token *const *rpn, size_t size, Node **root) {
    Stack stack;
    stack_init(&stack);
    enum errors err = OK;
    for (size_t i = 0; err == OK && i < size; ++i) {
        Node *node = (Node *)calloc(1, sizeof(Node));
        if (node == NULL) {
            err = MEMORY_ERROR;
            break;
        }
        node->token = rpn[i];
        StackItem item;
        if (rpn[i]->type == TOKEN_OPERATOR) {
            if (!is_unary(rpn[i]->op)) {
                err = stack_pop(&stack, &item);
                if (err == OK) node->right = item.node;
            }
            if (err == OK) {
                err = stack_pop(&stack, &item);
                if (err == OK) node->left = item.node;
            }
        }
        item.node = node;
        if (err == OK) err = stack_push(&stack, item);
        if (err != OK) tree_free(node);
    }
    if (err == OK && stack.size != 1) {
        err = PARSE_ERROR;
    }
    if (err == OK) {
        StackItem item;
        stack_pop(&stack, &item);
        *root = item.node;
    }
    while (stack.top != NULL) {
        StackItem item;
        stack_pop(&stack, &item);
        tree_free(item.node);
    }
    return err;
}

static enum errors checked_multiply(long long a, long long b, long long *result) {
    if (a > 0 ? (b > LLONG_MAX / a || b < LLONG_MIN / a)
              : (b > 0 ? a < LLONG_MIN / b : (a != 0 && b < LLONG_MAX / a))) {
        return OVERFLOW_ERROR;
    }
    *result = a * b;
    return OK;
}

static enum errors checked_power(long long base, long long exp, long long *result) {
    if (exp < 0) {
        return RANGE_ERROR;
    }
    long long value = 1;
    while (exp > 0) {
        if (exp & 1) {
            enum errors err = checked_multiply(value, base, &value);
            if (err != OK) return err;
        }
        exp >>= 1;
        if (exp > 0) {
            enum errors err = checked_multiply(base, base, &base);
            if (err != OK) return err;
        }
    }
    *result = value;
    return OK;
}

static enum errors apply_arithmetic(operation op, long long a, long long b, long long *result) {
    switch (op) {
        case OP_ADD:
            if ((b > 0 && a > LLONG_MAX - b) || (b < 0 && a < LLONG_MIN - b)) return OVERFLOW_ERROR;
            *result = a + b;
            return OK;
        case OP_SUB:
            if ((b < 0 && a > LLONG_MAX + b) || (b > 0 && a < LLONG_MIN + b)) return OVERFLOW_ERROR;
            *result = a - b;
            return OK;
        case OP_MUL:
            return checked_multiply(a, b, result);
        case OP_DIV:
        case OP_MOD:
            if (b == 0) return DIVISION_ERROR;
            if (a == LLONG_MIN && b == -1) return OVERFLOW_ERROR;
            *result = op == OP_DIV ? a / b : a % b;
            return OK;
        case OP_POW:
            return checked_power(a, b, result);
        case OP_NEG:
            if (a == LLONG_MIN) return OVERFLOW_ERROR;
            *result = -a;
            return OK;
        default:
            return INPUT_ERROR;
    }
}

static enum errors evaluate_rpn(const Token *const *rpn, size_t size, const Variable *vars, long long *result) {
    Stack stack;
    stack_init(&stack);
    enum errors err = OK;
    for (size_t i = 0; err == OK && i < size; ++i) {
        const Token *t = rpn[i];
        StackItem item;
        if (t->type == TOKEN_NUMBER) {
            item.number = t->number;
        } else if (t->type == TOKEN_VARIABLE) {
            item.number = vars[t->variable].value;
        } else {
            StackItem a;
            StackItem b;
            b.number = 0;
            if (!is_unary(t->op)) err = stack_pop(&stack, &b);
            if (err == OK) err = stack_pop(&stack, &a);
            if (err == OK) err = apply_arithmetic(t->op, a.number, b.number, &item.number);
        }
        if (err == OK) err = stack_push(&stack, item);
    }
    if (err == OK) {
        StackItem item;
        err = stack_pop(&stack, &item);
        if (err == OK) *result = item.number;
    }
    stack_clear(&stack);
    return err;
}

static int evaluate_tree(const Node *node, const Variable *vars) {
    const Token *t = node->token;
    if (t->type == TOKEN_NUMBER) return (int)t->number;
    if (t->type == TOKEN_VARIABLE) return (int)vars[t->variable].value;
    int a = evaluate_tree(node->left, vars);
    int b = node->right != NULL ? evaluate_tree(node->right, vars) : 0;
    switch (t->op) {
        case OP_NOT: return !a;
        case OP_AND: return a && b;
        case OP_NAND: return !(a && b);
        case OP_NOR: return !(a || b);
        case OP_COIMPL: return a && !b;
        case OP_OR: return a || b;
        case OP_IMPL: return !a || b;
        case OP_XOR: return a != b;
        case OP_EQUIV: return a == b;
        default: return 0;
    }
}

static const char *operator_text(operation op) {
    switch (op) {
        case OP_ADD: return "+";
        case OP_SUB: return "-";
        case OP_MUL: return "*";
        case OP_DIV: return "/";
        case OP_MOD: return "%";
        case OP_POW: return "^";
        case OP_NEG: return "neg";
        default: return "?";
    }
}

static const char *instruction_name(operation op) {
    switch (op) {
        case OP_ADD: return "ADD";
        case OP_SUB: return "SUB";
        case OP_MUL: return "MUL";
        case OP_DIV: return "DIV";
        case OP_MOD: return "MOD";
        case OP_POW: return "POW";
        case OP_NEG: return "NEG";
        default: return "UNKNOWN";
    }
}

static void write_token(FILE *f, const Token *t, const Variable *vars) {
    if (t->type == TOKEN_NUMBER) fprintf(f, "%lld", t->number);
    else if (t->type == TOKEN_VARIABLE) fprintf(f, "%s", vars[t->variable].name);
    else fprintf(f, "%s", operator_text(t->op));
}

static void write_tree(const Node *node, const Variable *vars, int depth) {
    if (node == NULL) {
        return;
    }
    printf("    %*s", depth * 2, "");
    write_token(stdout, node->token, vars);
    printf("\n");
    write_tree(node->left, vars, depth + 1);
    write_tree(node->right, vars, depth + 1);
}

static enum errors write_instructions(const char *path, const Token *const *rpn, size_t size,
                                      const Variable *vars) {
    FILE *f = fopen(path, "w");
    if (f == NULL) {
        return FILE_ERROR;
    }
    for (size_t i = 0; i < size; ++i) {
        if (rpn[i]->type == TOKEN_OPERATOR) {
            fprintf(f, "%s\n", instruction_name(rpn[i]->op));
        } else {
            fprintf(f, "PUSH ");
            write_token(f, rpn[i], vars);
            fprintf(f, "\n");
        }
    }
    int failed = ferror(f);
    if (fclose(f) != 0 || failed) {
        return FILE_ERROR;
    }
    return OK;
}

static enum errors read_line(FILE *f, char **out) {
    size_t size = 0;
    size_t capacity = 64;
    char *buf = (char *)malloc(capacity);
    if (buf == NULL) {
        return MEMORY_ERROR;
    }
    int c;
    while ((c = fgetc(f)) != EOF && c != '\n') {
        if (size + 1 == capacity) {
            char *tmp = (char *)realloc(buf, capacity * 2);
            if (tmp == NULL) {
                free(buf);
                return MEMORY_ERROR;
            }
            buf = tmp;
            capacity *= 2;
        }
        buf[size++] = c == '\0' ? '?' : (char)c;
    }
    if (ferror(f) || (c == EOF && size == 0)) {
        enum errors err = ferror(f) ? FILE_ERROR : END_OF_FILE;
        free(buf);
        return err;
    }
    if (size > 0 && buf[size - 1] == '\r') {
        --size;
    }
    buf[size] = '\0';
    *out = buf;
    return OK;
}

static enum errors parse_integer(const char *s, long long *value) {
    while (isspace((unsigned char)*s)) ++s;
    int negative = *s == '-';
    if (*s == '-' || *s == '+') ++s;
    if (!isdigit((unsigned char)*s)) {
        return PARSE_ERROR;
    }
    long long result = 0;
    while (isdigit((unsigned char)*s)) {
        int d = *s++ - '0';
        if (result > (LLONG_MAX - d) / 10) return OVERFLOW_ERROR;
        result = result * 10 + d;
    }
    while (isspace((unsigned char)*s)) ++s;
    if (*s != '\0') {
        return PARSE_ERROR;
    }
    *value = negative ? -result : result;
    return OK;
}

static enum errors read_variables(Expression *expr) {
    for (size_t i = 0; i < expr->var_count; ++i) {
        for (;;) {
            char *line = NULL;
            printf("    %s = ", expr->variables[i].name);
            fflush(stdout);
            enum errors err = read_line(stdin, &line);
            if (err == END_OF_FILE) return INPUT_ERROR;
            if (err != OK) return err;
            err = parse_integer(line, &expr->variables[i].value);
            free(line);
            if (err == OK) break;
            printf("    Некорректное число, повторите ввод\n");
        }
    }
    return OK;
}

static const char *error_text(enum errors err) {
    switch (err) {
        case OK: return "успешно";
        case ARGC_ERROR: return "неверные аргументы";
        case FILE_ERROR: return "ошибка работы с файлом";
        case PARSE_ERROR: return "синтаксическая ошибка";
        case RANGE_ERROR: return "значение вне допустимого диапазона (степень, длина, число переменных)";
        case MEMORY_ERROR: return "нет памяти";
        case INPUT_ERROR: return "значение переменной не задано";
        case BRACKET_ERROR: return "нарушен баланс скобок";
        case DIVISION_ERROR: return "деление на ноль";
        case OVERFLOW_ERROR: return "переполнение";
        default: return "неизвестная ошибка";
    }
}

static enum errors prepare(const char *line, run_mode mode, Expression *expr,
                           const Token ***rpn, size_t *size, Node **root) {
    enum errors err = check_brackets(line);
    if (err == OK) {
        err = mode == MODE_CALCULATE ? tokenize_arithmetic(line, expr) : tokenize_boolean(line, expr);
    }
    if (err == OK) err = check_syntax(expr);
    if (err == OK) err = to_rpn(expr, rpn, size);
    if (err == OK) err = build_tree(*rpn, *size, root);
    return err;
}

static enum errors calculate_line(const char *path, const char *line, size_t index) {
    Expression expr = {NULL, 0, 0, NULL, 0, 0};
    const Token **rpn = NULL;
    size_t size = 0;
    Node *root = NULL;
    char *asm_path = NULL;
    long long value = 0;

    printf("\n[%lu] %s\n", (unsigned long)index, line);
    enum errors err = prepare(line, MODE_CALCULATE, &expr, &rpn, &size, &root);
    if (err == OK) {
        printf("    ОПЗ:");
        for (size_t i = 0; i < size; ++i) {
            printf(" ");
            write_token(stdout, rpn[i], expr.variables);
        }
        printf("\n    Дерево:\n");
        write_tree(root, expr.variables, 1);
        asm_path = (char *)malloc(strlen(path) + 64);
        if (asm_path == NULL) err = MEMORY_ERROR;
    }
    if (err == OK) {
        sprintf(asm_path, "%s.expr%lu.asm", path, (unsigned long)index);
        err = write_instructions(asm_path, rpn, size, expr.variables);
        if (err == OK) printf("    Файл инструкций: %s\n", asm_path);
    }
    if (err == OK) err = read_variables(&expr);
    if (err == OK) err = evaluate_rpn(rpn, size, expr.variables, &value);
    if (err == OK) printf("    Значение: %lld\n", value);

    free(asm_path);
    tree_free(root);
    free(rpn);
    expression_free(&expr);
    return err;
}

static enum errors write_table(FILE *f, const Node *root, Variable *vars, size_t count) {
    for (size_t i = 0; i < count; ++i) {
        fprintf(f, "%s ", vars[i].name);
    }
    fprintf(f, "| F\n");
    for (unsigned long set = 0; set < (1ul << count); ++set) {
        for (size_t i = 0; i < count; ++i) {
            vars[i].value = (long long)((set >> (count - 1 - i)) & 1ul);
            fprintf(f, "%lld ", vars[i].value);
        }
        fprintf(f, "| %d\n", evaluate_tree(root, vars));
    }
    return ferror(f) ? FILE_ERROR : OK;
}

static enum errors table_line(FILE *out, const char *line, size_t index) {
    Expression expr = {NULL, 0, 0, NULL, 0, 0};
    const Token **rpn = NULL;
    size_t size = 0;
    Node *root = NULL;

    fprintf(out, "[%lu] %s\n", (unsigned long)index, line);
    enum errors err = prepare(line, MODE_TABLE, &expr, &rpn, &size, &root);
    if (err == OK && expr.var_count > MAX_TABLE_VARS) {
        err = RANGE_ERROR;
    }
    if (err == OK) {
        err = write_table(out, root, expr.variables, expr.var_count);
    } else {
        fprintf(out, "Ошибка: %s\n", error_text(err));
    }
    fprintf(out, "\n");

    tree_free(root);
    free(rpn);
    expression_free(&expr);
    return err;
}

static int is_blank(const char *s) {
    while (isspace((unsigned char)*s)) ++s;
    return *s == '\0';
}

static enum errors create_random_file(const char *source, char **out_path, FILE **out) {
    static const char alphabet[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789";
    const char *slash = strrchr(source, '/');
    const char *backslash = strrchr(source, '\\');
    if (backslash != NULL && (slash == NULL || backslash > slash)) {
        slash = backslash;
    }
    size_t dir = slash == NULL ? 0 : (size_t)(slash - source) + 1;
    char *path = (char *)malloc(dir + RANDOM_NAME_LEN + 5);
    if (path == NULL) {
        return MEMORY_ERROR;
    }
    memcpy(path, source, dir);
    for (int attempt = 0; attempt < NAME_ATTEMPTS; ++attempt) {
        for (int i = 0; i < RANDOM_NAME_LEN; ++i) {
            path[dir + i] = alphabet[rand() % (int)(sizeof(alphabet) - 1)];
        }
        strcpy(path + dir + RANDOM_NAME_LEN, ".txt");
        FILE *existing = fopen(path, "r");
        if (existing != NULL) {
            fclose(existing);
            continue;
        }
        *out = fopen(path, "w");
        if (*out == NULL) break;
        *out_path = path;
        return OK;
    }
    free(path);
    return FILE_ERROR;
}

static enum errors write_error(FILE **report, const char *path, const char *line,
                               size_t index, enum errors reason) {
    if (*report == NULL) {
        char *name = (char *)malloc(strlen(path) + 16);
        if (name == NULL) return MEMORY_ERROR;
        sprintf(name, "%s.errors.txt", path);
        *report = fopen(name, "w");
        if (*report != NULL) printf("Файл ошибок: %s\n", name);
        free(name);
        if (*report == NULL) return FILE_ERROR;
    }
    if (fprintf(*report, "[%lu] %s: %s\n", (unsigned long)index, line, error_text(reason)) < 0) {
        return FILE_ERROR;
    }
    return OK;
}

static enum errors process_file(const char *path, run_mode mode) {
    FILE *f = fopen(path, "r");
    if (f == NULL) {
        return FILE_ERROR;
    }
    FILE *out = NULL;
    char *out_path = NULL;
    enum errors err = OK;

    printf("\nФайл: %s\n", path);
    if (mode == MODE_TABLE) {
        err = create_random_file(path, &out_path, &out);
        if (err == OK) printf("Таблицы истинности: %s\n", out_path);
    }

    size_t index = 0;
    while (err == OK) {
        char *line = NULL;
        err = read_line(f, &line);
        if (err != OK) break;
        if (!is_blank(line)) {
            enum errors status = mode == MODE_TABLE ? table_line(out, line, index)
                                                    : calculate_line(path, line, index);
            if (status == MEMORY_ERROR || status == FILE_ERROR) {
                err = status;
            } else if (status != OK) {
                printf("    Ошибка в выражении %lu: %s\n", (unsigned long)index, error_text(status));
                if (mode == MODE_CALCULATE) {
                    err = write_error(&out, path, line, index, status);
                }
            }
            ++index;
        }
        free(line);
    }
    if (err == END_OF_FILE) {
        err = OK;
    }
    fclose(f);
    if (out != NULL && fclose(out) != 0 && err == OK) {
        err = FILE_ERROR;
    }
    free(out_path);
    return err;
}

int main(int argc, char *argv[]) {
    int flag = 0;
    int flags = 0;
    run_mode mode = MODE_CALCULATE;
    for (int i = 1; i < argc; ++i) {
        if (strcmp(argv[i], "--calculate") == 0) {
            mode = MODE_CALCULATE;
            flag = i;
            ++flags;
        } else if (strcmp(argv[i], "--table") == 0) {
            mode = MODE_TABLE;
            flag = i;
            ++flags;
        }
    }
    if (flags != 1 || argc < 3) {
        fprintf(stderr, "Использование: %s <--table | --calculate> <файл> [файл ...]\n", argv[0]);
        return ARGC_ERROR;
    }

    srand((unsigned int)time(NULL));
    enum errors result = OK;
    for (int i = 1; i < argc; ++i) {
        if (i == flag) continue;
        enum errors err = process_file(argv[i], mode);
        if (err != OK) {
            fprintf(stderr, "Ошибка при обработке %s: %s\n", argv[i], error_text(err));
            result = err;
        }
        if (err == MEMORY_ERROR) break;
    }
    return result;
}
