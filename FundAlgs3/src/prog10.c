#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <sys/stat.h>

#define MAX_DEPTH 1000

typedef enum {
    SUCCESS = 0,
    ERR_ARGS,
    ERR_NULL,
    ERR_MEMORY,
    ERR_VALUE,
    ERR_DEPTH,
    ERR_EMPTY,
    ERR_EOF,
    ERR_OPEN,
    ERR_READ,
    ERR_WRITE,
    ERR_SAME_FILE
} status_t;

static const char *status_text(status_t st) {
    switch (st) {
        case SUCCESS:       return "успех";
        case ERR_ARGS:      return "неверные аргументы командной строки";
        case ERR_NULL:      return "передан нулевой указатель";
        case ERR_MEMORY:    return "не удалось выделить память";
        case ERR_VALUE:     return "некорректное скобочное выражение";
        case ERR_DEPTH:     return "слишком глубокая вложенность";
        case ERR_EMPTY:     return "пустая строка";
        case ERR_EOF:       return "конец файла";
        case ERR_OPEN:      return "не удалось открыть файл";
        case ERR_READ:      return "ошибка чтения файла";
        case ERR_WRITE:     return "ошибка записи в файл";
        case ERR_SAME_FILE: return "входной и выходной файлы должны различаться";
        default:            return "неизвестная ошибка";
    }
}

typedef struct Node {
    char *name;
    struct Node **children;
    size_t count;
    size_t capacity;
    size_t height;
    size_t nodes;
} Node;

typedef struct {
    Node *root;
    size_t nodes;
    size_t height;
} Tree;

static status_t node_create(const char *name, size_t len, Node **out) {
    if (name == NULL || out == NULL) return ERR_NULL;
    if (*out != NULL || len == 0) return ERR_VALUE;

    Node *node = malloc(sizeof *node);
    if (node == NULL) return ERR_MEMORY;

    node->name = malloc(len + 1);
    if (node->name == NULL) {
        free(node);
        return ERR_MEMORY;
    }
    memcpy(node->name, name, len);
    node->name[len] = '\0';
    node->children = NULL;
    node->count = 0;
    node->capacity = 0;
    node->height = 1;
    node->nodes = 1;

    *out = node;
    return SUCCESS;
}

static void node_destroy(Node *node) {
    if (node == NULL) return;
    for (size_t i = 0; i < node->count; i++)
        node_destroy(node->children[i]);
    free(node->children);
    free(node->name);
    free(node);
}

static status_t node_add_child(Node *parent, Node *child) {
    if (parent == NULL || child == NULL) return ERR_NULL;

    if (parent->count == parent->capacity) {
        if (parent->capacity > SIZE_MAX / sizeof(Node *) / 2) return ERR_MEMORY;
        size_t new_cap = (parent->capacity == 0) ? 2 : parent->capacity * 2;
        Node **tmp = realloc(parent->children, new_cap * sizeof *tmp);
        if (tmp == NULL) return ERR_MEMORY;
        parent->children = tmp;
        parent->capacity = new_cap;
    }
    parent->children[parent->count] = child;
    parent->count++;
    parent->nodes += child->nodes;
    if (child->height + 1 > parent->height) parent->height = child->height + 1;
    return SUCCESS;
}

static void tree_destroy(Tree *tree) {
    if (tree == NULL) return;
    node_destroy(tree->root);
    tree->root = NULL;
    tree->nodes = 0;
    tree->height = 0;
}

static int is_space_char(char c) {
    return (c == ' ' || c == '\t' || c == '\n' ||
            c == '\v' || c == '\f' || c == '\r');
}

static int is_separator(char c) {
    return c == '(' || c == ')' || c == ',' || is_space_char(c);
}

static void skip_spaces(const char *s, size_t *pos) {
    while (s[*pos] != '\0' && is_space_char(s[*pos])) (*pos)++;
}

static status_t parse_node(const char *s, size_t *pos, size_t depth, Node **out) {
    if (s == NULL || pos == NULL || out == NULL) return ERR_NULL;
    if (depth > MAX_DEPTH) return ERR_DEPTH;

    skip_spaces(s, pos);
    size_t start = *pos;
    while (s[*pos] != '\0' && !is_separator(s[*pos])) (*pos)++;
    if (*pos == start) return ERR_VALUE;

    Node *node = NULL;
    status_t st = node_create(s + start, *pos - start, &node);
    if (st != SUCCESS) return st;

    skip_spaces(s, pos);
    if (s[*pos] == '(') {
        (*pos)++;
        int done = 0;
        while (!done) {
            Node *child = NULL;
            st = parse_node(s, pos, depth + 1, &child);
            if (st != SUCCESS) {
                node_destroy(node);
                return st;
            }
            st = node_add_child(node, child);
            if (st != SUCCESS) {
                node_destroy(child);
                node_destroy(node);
                return st;
            }
            skip_spaces(s, pos);
            if (s[*pos] == ',') {
                (*pos)++;
            } else if (s[*pos] == ')') {
                (*pos)++;
                done = 1;
            } else {
                node_destroy(node);
                return ERR_VALUE;
            }
        }
    }

    *out = node;
    return SUCCESS;
}

static status_t tree_parse(const char *line, Tree *out) {
    if (line == NULL || out == NULL) return ERR_NULL;
    if (out->root != NULL) return ERR_VALUE;

    size_t pos = 0;
    skip_spaces(line, &pos);
    if (line[pos] == '\0') return ERR_EMPTY;

    Node *root = NULL;
    status_t st = parse_node(line, &pos, 0, &root);
    if (st != SUCCESS) return st;

    skip_spaces(line, &pos);
    if (line[pos] != '\0') {
        node_destroy(root);
        return ERR_VALUE;
    }
    out->root = root;
    out->nodes = root->nodes;
    out->height = root->height;
    return SUCCESS;
}

static status_t node_print(FILE *out, const Node *node, size_t depth) {
    if (out == NULL || node == NULL) return ERR_NULL;
    if (fprintf(out, "%*s%s\n", (int)(depth * 2), "", node->name) < 0) return ERR_WRITE;
    for (size_t i = 0; i < node->count; i++) {
        status_t st = node_print(out, node->children[i], depth + 1);
        if (st != SUCCESS) return st;
    }
    return SUCCESS;
}

static status_t read_line(FILE *in, char **out) {
    if (in == NULL || out == NULL) return ERR_NULL;
    if (*out != NULL) return ERR_VALUE;

    size_t cap = 32, len = 0;
    char *buf = malloc(cap);
    if (buf == NULL) return ERR_MEMORY;

    int c;
    while ((c = fgetc(in)) != EOF && c != '\n') {
        if (len + 1 >= cap) {
            if (cap > SIZE_MAX / 2) { free(buf); return ERR_MEMORY; }
            char *nb = realloc(buf, cap * 2);
            if (nb == NULL) { free(buf); return ERR_MEMORY; }
            buf = nb;
            cap *= 2;
        }
        buf[len++] = (char)c;
    }
    if (ferror(in)) { free(buf); return ERR_READ; }
    if (c == EOF && len == 0) { free(buf); return ERR_EOF; }

    while (len > 0 && (buf[len-1] == ' ' || buf[len-1] == '\t' || buf[len-1] == '\r')) len--;
    buf[len] = '\0';
    *out = buf;
    return SUCCESS;
}

static status_t same_file(const char *a, const char *b, int *out) {
    if (a == NULL || b == NULL || out == NULL) return ERR_NULL;
    if (strcmp(a, b) == 0) { *out = 1; return SUCCESS; }
    struct stat sa, sb;
    if (stat(a, &sa) != 0 || stat(b, &sb) != 0) { *out = 0; return SUCCESS; }
    *out = (sa.st_ino != 0 && sa.st_dev == sb.st_dev && sa.st_ino == sb.st_ino);
    return SUCCESS;
}

static status_t process_file(FILE *in, FILE *out, size_t *out_trees) {
    if (in == NULL || out == NULL || out_trees == NULL) return ERR_NULL;
    *out_trees = 0;
    size_t line_no = 0;

    for (;;) {
        char *line = NULL;
        status_t st = read_line(in, &line);
        if (st == ERR_EOF) return SUCCESS;
        if (st != SUCCESS) return st;
        line_no++;

        Tree tree = {0};
        st = tree_parse(line, &tree);
        if (st == SUCCESS) {
            if (fprintf(out, "Строка %zu: %s\n", line_no, line) < 0) st = ERR_WRITE;
            if (st == SUCCESS && fprintf(out, "Узлов: %zu, высота: %zu\n", tree.nodes, tree.height) < 0)
                st = ERR_WRITE;
            if (st == SUCCESS) st = node_print(out, tree.root, 0);
            if (st == SUCCESS && fprintf(out, "\n") < 0) st = ERR_WRITE;
            if (st == SUCCESS) (*out_trees)++;
        } else if (st == ERR_EMPTY) {
            st = SUCCESS;
        } else if (st == ERR_VALUE || st == ERR_DEPTH) {
            if (fprintf(out, "Строка %zu: ошибка — %s\n\n", line_no, status_text(st)) < 0) st = ERR_WRITE;
            else st = SUCCESS;
        }

        tree_destroy(&tree);
        free(line);
        if (st != SUCCESS) return st;
    }
}

int main(int argc, char *argv[]) {
    if (argc != 3) {
        fprintf(stderr, "Использование: %s <входной файл> <выходной файл>\n", argv[0]);
        return ERR_ARGS;
    }
    if (argv[1][0] == '\0' || argv[2][0] == '\0') {
        fprintf(stderr, "Ошибка: путь к файлу не может быть пустым\n");
        return ERR_ARGS;
    }

    int same = 0;
    status_t st = same_file(argv[1], argv[2], &same);
    if (st == SUCCESS && same) st = ERR_SAME_FILE;
    if (st != SUCCESS) {
        fprintf(stderr, "Ошибка: %s\n", status_text(st));
        return st;
    }

    FILE *in = fopen(argv[1], "rb");
    if (in == NULL) {
        fprintf(stderr, "Ошибка: %s '%s'\n", status_text(ERR_OPEN), argv[1]);
        return ERR_OPEN;
    }
    FILE *out = fopen(argv[2], "wb");
    if (out == NULL) {
        fprintf(stderr, "Ошибка: %s '%s'\n", status_text(ERR_OPEN), argv[2]);
        fclose(in);
        return ERR_OPEN;
    }

    size_t trees = 0;
    st = process_file(in, out, &trees);
    if (fclose(in) != 0 && st == SUCCESS) st = ERR_READ;
    if (fclose(out) != 0 && st == SUCCESS) st = ERR_WRITE;

    if (st != SUCCESS) {
        fprintf(stderr, "Ошибка: %s\n", status_text(st));
        return st;
    }
    printf("Построено деревьев: %zu. Результат записан в '%s'\n", trees, argv[2]);
    if (fflush(stdout) != 0) return ERR_WRITE;
    return SUCCESS;
}