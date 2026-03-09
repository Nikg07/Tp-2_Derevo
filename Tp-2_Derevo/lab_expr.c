#define _CRT_SECURE_NO_WARNINGS 1
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <limits.h>

// ===== Ñ×¨Ò×ÈÊÈ ÏÀÌßÒÈ =====
int malloc_count = 0;
int free_count = 0;

void* my_malloc(size_t size) {
    malloc_count++;
    return malloc(size);
}

void my_free(void* ptr) {
    if (ptr) {
        free_count++;
        free(ptr);
    }
}

// ===== ÑÒÐÓÊÒÓÐÀ ÄÅÐÅÂÀ =====
typedef enum { NODE_NUM, NODE_VAR, NODE_UNARY, NODE_BINARY } NodeType;

typedef struct Node {
    NodeType type;
    union {
        int num;                 // NODE_NUM
        char var;                // NODE_VAR
        struct {                  // NODE_UNARY
            char op;              // '!' èëè '-'
            struct Node* child;
        } unary;
        struct {                  // NODE_BINARY
            char op;              // '+', '-', '*', '/', '%', '#'
            struct Node* left;
            struct Node* right;
        } binary;
    } data;
} Node;

Node* create_num(int val) {
    Node* n = (Node*)my_malloc(sizeof(Node));
    n->type = NODE_NUM;
    n->data.num = val;
    return n;
}

Node* create_var(char c) {
    Node* n = (Node*)my_malloc(sizeof(Node));
    n->type = NODE_VAR;
    n->data.var = c;
    return n;
}

Node* create_unary(char op, Node* child) {
    Node* n = (Node*)my_malloc(sizeof(Node));
    n->type = NODE_UNARY;
    n->data.unary.op = op;
    n->data.unary.child = child;
    return n;
}

Node* create_binary(char op, Node* left, Node* right) {
    Node* n = (Node*)my_malloc(sizeof(Node));
    n->type = NODE_BINARY;
    n->data.binary.op = op;
    n->data.binary.left = left;
    n->data.binary.right = right;
    return n;
}

void free_tree(Node* node) {
    if (!node) return;
    if (node->type == NODE_UNARY)
        free_tree(node->data.unary.child);
    else if (node->type == NODE_BINARY) {
        free_tree(node->data.binary.left);
        free_tree(node->data.binary.right);
    }
    my_free(node);
}

// ===== ÂÛÂÎÄ ÄÅÐÅÂÀ =====
void print_prefix(Node* node, FILE* out) {
    if (!node) return;
    switch (node->type) {
    case NODE_NUM:
        fprintf(out, "%d", node->data.num);
        break;
    case NODE_VAR:
        fprintf(out, "%c", node->data.var);
        break;
    case NODE_UNARY:
        fprintf(out, "%c(", node->data.unary.op);
        print_prefix(node->data.unary.child, out);
        fprintf(out, ")");
        break;
    case NODE_BINARY:
        fprintf(out, "%c(", node->data.binary.op);
        print_prefix(node->data.binary.left, out);
        fprintf(out, ",");
        print_prefix(node->data.binary.right, out);
        fprintf(out, ")");
        break;
    }
}

void print_postfix(Node* node, FILE* out) {
    if (!node) return;
    switch (node->type) {
    case NODE_NUM:
        fprintf(out, "%d", node->data.num);
        break;
    case NODE_VAR:
        fprintf(out, "%c", node->data.var);
        break;
    case NODE_UNARY:
        fprintf(out, "(");
        print_postfix(node->data.unary.child, out);
        fprintf(out, ")%c", node->data.unary.op);
        break;
    case NODE_BINARY:
        fprintf(out, "(");
        print_postfix(node->data.binary.left, out);
        fprintf(out, ",");
        print_postfix(node->data.binary.right, out);
        fprintf(out, ")%c", node->data.binary.op);
        break;
    }
}

// ===== ÏÐÎÂÅÐÊÀ ÄÎÏÓÑÒÈÌÛÕ ÑÈÌÂÎËÎÂ =====
int is_valid_expr_char(char c) {
    if (isdigit(c)) return 1;
    if (islower(c)) return 1;
    if (strchr("+-*/%#!()", c)) return 1;
    if (isspace(c)) return 1;
    return 0;
}

int is_valid_expr(const char* s) {
    for (; *s; s++)
        if (!is_valid_expr_char(*s)) return 0;
    return 1;
}

// ===== ÏÀÐÑÅÐ ÈÍÔÈÊÑÍÎÉ ÇÀÏÈÑÈ =====
typedef struct {
    const char* s;
    int pos;
} ParserInfix;

void skip_spaces_inf(ParserInfix* p) {
    while (p->s[p->pos] && isspace(p->s[p->pos])) p->pos++;
}

char current_char_inf(ParserInfix* p) {
    skip_spaces_inf(p);
    return p->s[p->pos];
}

int eof_inf(ParserInfix* p) {
    skip_spaces_inf(p);
    return p->s[p->pos] == '\0';
}

Node* parse_primary(ParserInfix* p);
Node* parse_factor(ParserInfix* p);
Node* parse_term(ParserInfix* p);
Node* parse_expression(ParserInfix* p);

Node* parse_primary(ParserInfix* p) {
    int minus_cnt = 0;
    while (current_char_inf(p) == '-') {
        minus_cnt++;
        p->pos++;
        skip_spaces_inf(p);
    }

    Node* node = NULL;
    char c = current_char_inf(p);
    if (c == '(') {
        p->pos++;
        node = parse_expression(p);
        if (!node) return NULL;
        if (current_char_inf(p) != ')') {
            free_tree(node);
            return NULL;
        }
        p->pos++;
    }
    else if (isdigit(c)) {
        long long val = 0;
        int digits = 0;
        while (isdigit(p->s[p->pos])) {
            val = val * 10 + (p->s[p->pos] - '0');
            if (val > 2147483647) return NULL;
            p->pos++;
            digits++;
        }
        if (digits == 0) return NULL;
        node = create_num((int)val);
    }
    else if (islower(c)) {
        node = create_var(c);
        p->pos++;
    }
    else {
        return NULL;
    }

    skip_spaces_inf(p);
    if (current_char_inf(p) == '!') {
        p->pos++;
        node = create_unary('!', node);
    }

    while (minus_cnt-- > 0)
        node = create_unary('-', node);

    return node;
}

Node* parse_factor(ParserInfix* p) {
    Node* left = parse_primary(p);
    if (!left) return NULL;
    while (1) {
        skip_spaces_inf(p);
        char op = current_char_inf(p);
        if (op == '#') {
            p->pos++;
            Node* right = parse_primary(p);
            if (!right) {
                free_tree(left);
                return NULL;
            }
            left = create_binary('#', left, right);
        }
        else {
            break;
        }
    }
    return left;
}

Node* parse_term(ParserInfix* p) {
    Node* left = parse_factor(p);
    if (!left) return NULL;
    while (1) {
        skip_spaces_inf(p);
        char op = current_char_inf(p);
        if (op == '*' || op == '/' || op == '%') {
            p->pos++;
            Node* right = parse_factor(p);
            if (!right) {
                free_tree(left);
                return NULL;
            }
            left = create_binary(op, left, right);
        }
        else {
            break;
        }
    }
    return left;
}

Node* parse_expression(ParserInfix* p) {
    Node* left = parse_term(p);
    if (!left) return NULL;
    while (1) {
        skip_spaces_inf(p);
        char op = current_char_inf(p);
        if (op == '+' || op == '-') {
            p->pos++;
            Node* right = parse_term(p);
            if (!right) {
                free_tree(left);
                return NULL;
            }
            left = create_binary(op, left, right);
        }
        else {
            break;
        }
    }
    return left;
}

Node* parse_infix(const char* str) {
    ParserInfix p;
    p.s = str;
    p.pos = 0;
    Node* res = parse_expression(&p);
    if (res && !eof_inf(&p)) {
        free_tree(res);
        return NULL;
    }
    return res;
}

// ===== ÏÀÐÑÅÐ ÏÐÅÔÈÊÑÍÎÉ ÇÀÏÈÑÈ =====
typedef struct {
    const char* s;
    int pos;
} ParserPrefix;

void skip_spaces_pref(ParserPrefix* p) {
    while (p->s[p->pos] && isspace(p->s[p->pos])) p->pos++;
}

Node* parse_prefix_sub(ParserPrefix* p) {
    skip_spaces_pref(p);
    char c = p->s[p->pos];
    if (c == '\0') return NULL;
    if (isdigit(c)) {
        long long val = 0;
        while (isdigit(p->s[p->pos])) {
            val = val * 10 + (p->s[p->pos] - '0');
            if (val > 2147483647) return NULL;
            p->pos++;
        }
        return create_num((int)val);
    }
    if (islower(c)) {
        p->pos++;
        return create_var(c);
    }
    if (strchr("+-*/%#!", c)) {
        p->pos++;                      // îïåðàòîð
        skip_spaces_pref(p);
        if (p->s[p->pos] != '(') return NULL;
        p->pos++;                      // '('
        Node* left = parse_prefix_sub(p);
        if (!left) return NULL;
        skip_spaces_pref(p);
        if (p->s[p->pos] == ',') {
            p->pos++;                   // çàïÿòàÿ
            Node* right = parse_prefix_sub(p);
            if (!right) {
                free_tree(left);
                return NULL;
            }
            skip_spaces_pref(p);
            if (p->s[p->pos] != ')') {
                free_tree(left);
                free_tree(right);
                return NULL;
            }
            p->pos++;                   // ')'
            return create_binary(c, left, right);
        }
        else if (p->s[p->pos] == ')') {
            p->pos++;                   // ')'
            return create_unary(c, left);
        }
        else {
            free_tree(left);
            return NULL;
        }
    }
    return NULL;
}

Node* parse_prefix(const char* str) {
    ParserPrefix p;
    p.s = str;
    p.pos = 0;
    Node* res = parse_prefix_sub(&p);
    if (res) {
        skip_spaces_pref(&p);
        if (p.s[p.pos] != '\0') {
            free_tree(res);
            return NULL;
        }
    }
    return res;
}

// ===== ÏÀÐÑÅÐ ÏÎÑÒÔÈÊÑÍÎÉ ÇÀÏÈÑÈ =====
typedef struct {
    const char* s;
    int pos;
} ParserPostfix;

void skip_spaces_post(ParserPostfix* p) {
    while (p->s[p->pos] && isspace(p->s[p->pos])) p->pos++;
}

Node* parse_postfix_sub(ParserPostfix* p) {
    skip_spaces_post(p);
    char c = p->s[p->pos];
    if (c == '\0') return NULL;
    if (isdigit(c)) {
        long long val = 0;
        while (isdigit(p->s[p->pos])) {
            val = val * 10 + (p->s[p->pos] - '0');
            if (val > 2147483647) return NULL;
            p->pos++;
        }
        return create_num((int)val);
    }
    if (islower(c)) {
        p->pos++;
        return create_var(c);
    }
    if (c == '(') {
        p->pos++;                       // '('
        Node* left = parse_postfix_sub(p);
        if (!left) return NULL;
        skip_spaces_post(p);
        if (p->s[p->pos] == ',') {
            p->pos++;                    // çàïÿòàÿ
            Node* right = parse_postfix_sub(p);
            if (!right) {
                free_tree(left);
                return NULL;
            }
            skip_spaces_post(p);
            if (p->s[p->pos] != ')') {
                free_tree(left);
                free_tree(right);
                return NULL;
            }
            p->pos++;                    // ')'
            skip_spaces_post(p);
            char op = p->s[p->pos];
            if (!strchr("+-*/%#!", op)) {
                free_tree(left);
                free_tree(right);
                return NULL;
            }
            p->pos++;
            return create_binary(op, left, right);
        }
        else if (p->s[p->pos] == ')') {
            p->pos++;                    // ')'
            skip_spaces_post(p);
            char op = p->s[p->pos];
            if (!strchr("+-*/%#!", op)) {
                free_tree(left);
                return NULL;
            }
            p->pos++;
            return create_unary(op, left);
        }
        else {
            free_tree(left);
            return NULL;
        }
    }
    return NULL;
}

Node* parse_postfix(const char* str) {
    ParserPostfix p;
    p.s = str;
    p.pos = 0;
    Node* res = parse_postfix_sub(&p);
    if (res) {
        skip_spaces_post(&p);
        if (p.s[p.pos] != '\0') {
            free_tree(res);
            return NULL;
        }
    }
    return res;
}

// ===== ÃËÎÁÀËÜÍÎÅ ÄÅÐÅÂÎ =====
Node* root = NULL;

// ===== ÂÑÏÎÌÎÃÀÒÅËÜÍÀß ÔÓÍÊÖÈß ÄËß INCORRECT =====
void print_incorrect(FILE* out) {
    fprintf(out, "incorrect\n");
}

// ===== ÃËÀÂÍÀß ÔÓÍÊÖÈß =====
int main() {
    FILE* input = fopen("input.txt", "r");
    FILE* output = fopen("output.txt", "w");
    if (!output) {
        if (input) fclose(input);
        return 1;
    }

    char line[10000];
    if (input) {
        while (fgets(line, sizeof(line), input)) {
            // óäàëÿåì \r è \n
            line[strcspn(line, "\r\n")] = '\0';
            // óäàëÿåì ïðîáåëû â êîíöå
            size_t len = strlen(line);
            while (len > 0 && isspace((unsigned char)line[len - 1])) {
                line[len - 1] = '\0';
                len--;
            }
            if (line[0] == '\0') continue;   // ïóñòàÿ ñòðîêà

            // êîïèÿ äëÿ strtok
            char* line_copy = (char*)my_malloc(strlen(line) + 1);
            if (!line_copy) continue;
            strcpy(line_copy, line);

            char* cmd = strtok(line_copy, " \t");
            if (!cmd) {
                my_free(line_copy);
                print_incorrect(output);
                continue;
            }

            // àðãóìåíò – îñòàòîê ñòðîêè ïîñëå êîìàíäû
            char* args = line + strlen(cmd);
            while (*args == ' ' || *args == '\t') args++;

            int handled = 0;

            if (strcmp(cmd, "parse") == 0) {
                if (*args == '\0') {
                    print_incorrect(output);
                }
                else if (!is_valid_expr(args)) {
                    fprintf(output, "incorrect\n");
                }
                else {
                    Node* new_root = parse_infix(args);
                    if (new_root) {
                        if (root) free_tree(root);
                        root = new_root;
                        fprintf(output, "success\n");
                    }
                    else {
                        fprintf(output, "incorrect\n");
                    }
                }
                handled = 1;
            }
            else if (strcmp(cmd, "load_prf") == 0) {
                if (*args == '\0') {
                    print_incorrect(output);
                }
                else if (!is_valid_expr(args)) {
                    fprintf(output, "incorrect\n");
                }
                else {
                    Node* new_root = parse_prefix(args);
                    if (new_root) {
                        if (root) free_tree(root);
                        root = new_root;
                        fprintf(output, "success\n");
                    }
                    else {
                        fprintf(output, "incorrect\n");
                    }
                }
                handled = 1;
            }
            else if (strcmp(cmd, "load_pst") == 0) {
                if (*args == '\0') {
                    print_incorrect(output);
                }
                else if (!is_valid_expr(args)) {
                    fprintf(output, "incorrect\n");
                }
                else {
                    Node* new_root = parse_postfix(args);
                    if (new_root) {
                        if (root) free_tree(root);
                        root = new_root;
                        fprintf(output, "success\n");
                    }
                    else {
                        fprintf(output, "incorrect\n");
                    }
                }
                handled = 1;
            }
            else if (strcmp(cmd, "save_prf") == 0) {
                if (*args != '\0') {
                    print_incorrect(output);
                }
                else if (root == NULL) {
                    fprintf(output, "not_loaded\n");
                }
                else {
                    print_prefix(root, output);
                    fprintf(output, "\n");
                }
                handled = 1;
            }
            else if (strcmp(cmd, "save_pst") == 0) {
                if (*args != '\0') {
                    print_incorrect(output);
                }
                else if (root == NULL) {
                    fprintf(output, "not_loaded\n");
                }
                else {
                    print_postfix(root, output);
                    fprintf(output, "\n");
                }
                handled = 1;
            }

            if (!handled) {
                print_incorrect(output);
            }

            my_free(line_copy);
        }
        fclose(input);
    }

    fclose(output);
    if (root) free_tree(root);

    // ñòàòèñòèêà ïàìÿòè
    FILE* memstat = fopen("memstat.txt", "w");
    if (memstat) {
        fprintf(memstat, "malloc:%d\n", malloc_count);
        fprintf(memstat, "calloc:0\n");
        fprintf(memstat, "realloc:0\n");
        fprintf(memstat, "free:%d\n", free_count);
        fclose(memstat);
    }
    return 0;
}