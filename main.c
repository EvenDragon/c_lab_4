#include <stdio.h>
#include <float.h>
#include <math.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "structures.h"

// tree
Node* create_node(NodeType type, Node* left, Node* right)
{
    Node* new_node = malloc(sizeof(Node));
    if (new_node == NULL)
        return NULL;
    
    new_node->type = type;
    new_node->name = NULL;
    new_node->value = 0;
    new_node->left = left;
    new_node->right = right;
    return new_node;
}

Node* create_number(double value)
{
    Node *new_node = create_node(NUM, NULL, NULL);
    if (new_node==NULL) return NULL;

    new_node->value = value;
    return new_node;
}

Node* create_variable(const char* name_pos, size_t len)
{
    char *name = malloc(len+1);
    if (name == NULL) return NULL;
    memcpy(name, name_pos, len);
    name[len] = '\0';

    Node *new_node = create_node(VAR, NULL, NULL);
    if (new_node==NULL) 
    {
        free(name);
        return NULL;
    }

    new_node->name = name;
    return new_node;
}

void free_tree(Node* root)
{
    if(root==NULL) return;
    free_tree(root->left);
    free_tree(root->right);
    free(root->name);
    free(root);
}

static const char *names[] = {
    "NUM", "VAR", "c_pi", "c_e",
    "+", "-", "*", "/", "^",
    "~", "#", "`",
    "sin", "cos", "tg", "ctg", "log", "ln"
};
static void print_tree_rec(Node *root, int lvl)
{
    if(root == NULL) return;
    print_tree_rec(root->right, lvl+1);
    printf("%*s", lvl*4, "");
    if (root->type == NUM)
        printf("%g\n", root->value);
    else if (root->type == VAR)
        printf("%s\n", root->name);
    else
        printf("%s\n", names[root->type]);
    
    print_tree_rec(root->left, lvl+1);
}

void print_tree(Node *root)
{
    print_tree_rec(root, 0);
}

// trie
Trie* create_trie(void)
{
    return calloc(1,sizeof(Trie));
}

void free_trie(Trie *root)
{
    if (root == NULL) return;
    for (int i = 0; i < 26; i++)
        free_trie(root->children[i]);
    free(root);
}

int trie_insert(Trie *root, const char *name, double value)
{
    if (root == NULL) return 2;
    if (name == NULL || *name == '\0') return 3;

    while (*name != '\0')
    {
        if (*name < 'a' || *name > 'z') return 4;
        int index = *name - 'a';
        if (root->children[index] == NULL)
        {
            root->children[index] = create_trie();
            if (root->children[index] == NULL) return 5;
        }
        root = root->children[index];
        name++;
    }
    root->value = value;
    root->has_value = 1;
    return 0;
}

int trie_get(const Trie *root, const char *name, double *value)
{
    if (root == NULL) return 2;
    if (name == NULL || *name == '\0') return 3;
    if (value == NULL) return 7;

    while (*name != '\0')
    {
        if (*name < 'a' || *name > 'z') return 4;
        int index = *name - 'a';
        if (root != NULL)
            root = root->children[index];
        name++;
    }

    if (root == NULL || !root->has_value) return 6;
    *value = root->value;
    return 0;
}

// reducing tree    
static int is_zero(const Node *root)
{
    if (root == NULL) return 0;
    return (root->type == NUM && root->value == 0);
}

static int is_one(const Node *root)
{
    if (root == NULL) return 0;
    return (root->type == NUM && root->value == 1);
}

static int is_const(const Node *root)
{
    if (root == NULL) return 0;
    return (root->type == NUM || root->type == C_E || root->type == C_PI);
}

static double get_const_value(const Node *root)
{
    if (!is_const(root)) return NAN;
    if (root->type == C_PI) return acos(-1.0);
    if (root->type == C_E) return exp(1.0);
    return root->value;
}

static int calculate(NodeType type, double a, double b, double *result)
{
    if (result == NULL || !isfinite(a)) return 1;
    if ((type == ADD || type == SUB || type == MULT || type == DIV ||
         type == POW || type == LOG) && !isfinite(b)) return 1;

    const double pi = acos(-1.0);
    double value;

    switch (type)
    {
    case ADD:
        value = a + b;
        break;
    case SUB:
        value = a - b;
        break;
    case MULT:
        value = a * b;
        break;
    case DIV:
        if (b == 0) return 1;
        value = a / b;
        break;
    case POW:
        if (a == 0 && b <= 0) return 1;
        if (a < 0 && b != trunc(b)) return 1;
        value = pow(a, b);
        break;
    case NEG:
        value = -a;
        break;
    case INV:
        if (a == 0) return 1;
        value = 1.0 / a;
        break;
    case SIN:
        value = fmod(a, pi) == 0 ? 0 : sin(a);
        break;
    case COS:
        value = fabs(fmod(a, pi)) == pi / 2 ? 0 : cos(a);
        break;
    case TG:
        if (fabs(fmod(a, pi)) == pi / 2) return 1;
        value = fmod(a, pi) == 0 ? 0 : tan(a);
        break;
    case CTG:
        if (fmod(a, pi) == 0) return 1;
        value = fabs(fmod(a, pi)) == pi / 2 ? 0 : cos(a) / sin(a);
        break;
    case LN:
        if (a <= 0) return 1;
        value = log(a);
        break;
    case LOG:
        if (a <= 0 || b <= 0 || b == 1) return 1;
        value = log(a) / log(b);
        break;
    default:
        return 1;
    }

    if (!isfinite(value)) return 1;
    *result = value;
    return 0;
}

static Node* replace_with_number(Node *root, double value)
{
    if (root == NULL) return NULL;

    free_tree(root->left);
    free_tree(root->right);
    free(root->name);

    root->left = NULL;
    root->right = NULL;
    root->name = NULL;
    root->type = NUM;
    root->value = value;
    return root;
}

static Node* keep_left(Node *root)
{
    if (root == NULL) return NULL;
    Node *left = root->left;
    Node *right = root->right;
    free(root);
    free_tree(right);
    return left;
}

static Node* keep_right(Node *root)
{
    if (root == NULL) return NULL;
    Node *left = root->left;
    Node *right = root->right;
    free(root);
    free_tree(left);
    return right;
}

static int equal_tree(const Node *a, const Node *b)
{
    if (a == NULL && b == NULL) return 1;
    if (a == NULL || b == NULL) return 0;
    if (a->type != b->type) return 0;

    if (a->type == NUM)
    {
            if (a->value != b->value) return 0;
        else return 1;
    }
    else if (a->type == VAR)
    {
        if (strcmp(a->name, b->name) != 0) return 0;
        else return 1;
    }
    else
    {
        return equal_tree(a->left, b->left) &&
                equal_tree(a->right, b->right);
    }
}

static Node* reduce_tree(Node *root)
{
    if (root == NULL) return NULL;
    if (root->left == NULL) return root;

    root->left = reduce_tree(root->left);
    if (root->left == NULL)
    {
        free_tree(root);
        return NULL;
    }

    if (root->right != NULL)
    {
        root->right = reduce_tree(root->right);
        if (root->right == NULL)
        {
            free_tree(root);
            return NULL;
        }
    }

    //reducing to number
    if (is_const(root->left) && (root->right == NULL || is_const(root->right)))
    {
        double a = get_const_value(root->left);
        double b = root->right == NULL ? 0 : get_const_value(root->right);
        double result;
        int err = calculate(root->type, a, b, &result);
        if (err != 0)
        {
            free_tree(root);
            return NULL;
        }
        return replace_with_number(root, result);
    }

    //reducing one-siders
    switch (root->type)
    {
    case ADD:
        if (is_zero(root->left))
            return keep_right(root);
        if (is_zero(root->right))
            return keep_left(root);
        if (equal_tree(root->left, root->right))
        {
            root->left = replace_with_number(root->left, 2);
            root->type = MULT;
            return root;
        }
        break;
    case SUB:
        if (is_zero(root->right))
            return keep_left(root);
        if (equal_tree(root->left, root->right))
            return replace_with_number(root, 0);
        break;
    case MULT:
        if (is_zero(root->left) || is_one(root->right))
            return keep_left(root);
        if (is_zero(root->right) || is_one(root->left))
            return keep_right(root);
        break;
    case DIV:
        if (is_zero(root->right))
        {
            free_tree(root);
            return NULL;
        }
        if (is_one(root->right))
            return keep_left(root);
        if (equal_tree(root->left, root->right))
            return replace_with_number(root, 1);
        if (is_zero(root->left))
            return keep_left(root);
        break;
    case POW:
        if (is_one(root->right))
            return keep_left(root);
        if (is_zero(root->right) && !is_zero(root->left))
            return replace_with_number(root, 1);
        break;
    default:
        break;
    }
    return root;
}

static Node* copy_tree(const Node *root)
{
    if (root == NULL) return NULL;

    switch (root->type)
    {
        case NUM:
            return create_number(root->value);
        case VAR:
            return create_variable(root->name, strlen(root->name));
        default:
        {
            Node *copy = create_node(root->type, NULL, NULL);
            if (copy == NULL) return NULL;

            if(root->left != NULL)
            {
                copy->left = copy_tree(root->left);
                if (copy->left == NULL)
                {
                    free_tree(copy);
                    return NULL;
                }
            }
            if(root->right != NULL)
            {
                copy->right = copy_tree(root->right);
                if (copy->right == NULL)
                {
                    free_tree(copy);
                    return NULL;
                }
            }
            return copy;
        }
    }
}

void free_expression(Expression *expr)
{
    if (expr == NULL) return;
    free_tree(expr->original);
    free_tree(expr->reduced);
    free(expr);
}

// for error handling
static Node* create_unary(NodeType type, Node *left)
{
    if (left == NULL) return NULL;
    Node *root = create_node(type, left, NULL);
    if (root == NULL)
    {
        free_tree(left);
    }
    return root;
}

static Node* create_binary(NodeType type, Node *left, Node *right)
{
    Node *root = NULL;
    if (left != NULL && right != NULL)
        root = create_node(type, left, right);

    if (root == NULL)
    {
        free_tree(left);
        free_tree(right);
    }
    return root;
}

// differentianting
static Node* differentiate(const Node *root, const char *var)
{
    if (root == NULL) return NULL;

    switch (root->type)
    {
        case NUM:
        case C_E:
        case C_PI:
            return create_number(0);
        case VAR:
        {
            return create_number(strcmp(root->name, var)==0 ? 1 : 0);
        }
        case SUB:
        case ADD:
        {
            Node * left = differentiate(root->left, var);
            if (left == NULL) return NULL;
            Node * right = differentiate(root->right, var);
            if (right == NULL)
            {
                free_tree(left);
                return NULL;
            }
            Node *copy = create_node(root->type, left, right);
            if (copy == NULL)
            {
                free_tree(left);
                free_tree(right);
            }
            return copy;
        }
        case MULT:
        {
            // (u*v)' = u'*v + u*v'
            Node *left = create_binary(MULT, differentiate(root->left, var),
                                      copy_tree(root->right));
            if (left == NULL) return NULL;

            Node *right = create_binary(MULT, copy_tree(root->left),
                                       differentiate(root->right, var));
            return create_binary(ADD, left, right);
        }
        case DIV:
        {
            // (u/v)' = (u'*v - u*v') / v^2
            Node *left = create_binary(MULT, differentiate(root->left, var),
                                      copy_tree(root->right));
            if (left == NULL) return NULL;

            Node *right = create_binary(MULT, copy_tree(root->left),
                                       differentiate(root->right, var));
            Node *numerator = create_binary(SUB, left, right);
            if (numerator == NULL) return NULL;

            Node *denominator = create_binary(POW, copy_tree(root->right),
                                             create_number(2));
            return create_binary(DIV, numerator, denominator);
        }
        case POW:
        {
            if (is_const(root->right))
            {
                // (u^n)'
                double n = get_const_value(root->right);
                if (n == 0) return create_number(0);
                if (n == 1) return differentiate(root->left, var);

                Node *power = create_binary(POW, copy_tree(root->left), create_number(n-1));
                if(power == NULL) return NULL;

                Node *mult = create_binary(MULT, create_number(n), power);
                if(mult == NULL) return NULL;

                Node *copy = create_binary(MULT, mult, differentiate(root->left, var));
                return copy;
            }
            else if (is_const(root->left))
            {
                // (a^v)'
                double a = get_const_value(root->left);
                double ln_a;
                if (calculate(LN, a, 0, &ln_a) != 0) return NULL;

                Node *mult = create_binary(MULT, copy_tree(root), create_number(ln_a));
                if (mult == NULL) return NULL;

                return create_binary(MULT, mult, differentiate(root->right, var));
            }
            else
            {
                // (u^v)' = u^v * (v'*ln(u) + v*u'/u)
                Node *ln = create_unary(LN, copy_tree(root->left));
                if (ln == NULL) return NULL;

                Node *left = create_binary(MULT, differentiate(root->right, var), ln);
                if (left == NULL) return NULL;

                Node *numerator = create_binary(MULT, copy_tree(root->right),
                                               differentiate(root->left, var));
                Node *right = create_binary(DIV, numerator, copy_tree(root->left));
                Node *sum = create_binary(ADD, left, right);
                if (sum == NULL) return NULL;

                return create_binary(MULT, copy_tree(root), sum);
            }
        }
        case NEG:
            return create_unary(NEG, differentiate(root->left, var));
        case INV:
        {
            Node *denominator = create_binary(POW, copy_tree(root->left), create_number(2));
            if (denominator == NULL) return NULL;

            Node *division = create_binary(DIV, differentiate(root->left, var), denominator);
            return create_unary(NEG, division);
        }
        case SIN:
        case COS:
        {
            NodeType type = root->type == SIN ? COS : SIN;

            Node *left = create_unary(type, copy_tree(root->left));
            if (left == NULL) return NULL;

            Node *mult = create_binary(MULT, left, differentiate(root->left, var));
            if (mult == NULL) return NULL;

            if (root->type == COS)
                mult = create_unary(NEG, mult);
            return mult;
        }
        case TG:
        case CTG:
        {
            NodeType type = root->type == TG ? COS : SIN;

            Node *func = create_unary(type, copy_tree(root->left));
            if (func == NULL) return NULL;

            Node *denominator = create_binary(POW, func, create_number(2));
            if (denominator == NULL) return NULL;

            Node *division = create_binary(DIV, differentiate(root->left, var), denominator);
            if (division == NULL) return NULL;

            if (root->type == CTG)
                division = create_unary(NEG, division);
            return division;
        }
        case LN:
            return create_binary(DIV, differentiate(root->left, var),
                                 copy_tree(root->left));
        case LOG:
        {
            // log(u, v) = ln(u) / ln(v)
            Node *left = create_unary(LN, copy_tree(root->left));
            if (left == NULL) return NULL;

            Node *right = create_unary(LN, copy_tree(root->right));
            Node *division = reduce_tree(create_binary(DIV, left, right));
            if (division == NULL) return NULL;

            Node *ans = differentiate(division, var);
            free_tree(division);
            return ans;
        }
        default:
            return NULL;
        }
}

Node* derivative(const Node *root, const char *var)
{
    if (root == NULL || var == NULL || *var == '\0') return NULL;
    Node * ans = differentiate(root, var);
    if (ans == NULL) return NULL;
    return reduce_tree(ans);
}

// parsing
static Node* parse_expression(Parser *parser);

static Node* parse_function(Parser *parser, size_t len)
{
    NodeType type;
    const char *start = parser->pos;
    parser->pos += len+1;
    Node *left = parse_expression(parser);
    if (left == NULL) return NULL;
    Node *right = NULL;

    if (len == 3 && strncmp(start, "sin", 3) == 0)
        type = SIN;
    else if (len == 3 && strncmp(start, "cos", 3) == 0)
        type = COS;
    else if (len == 2 && strncmp(start, "tg", 2) == 0)
        type = TG;
    else if (len == 3 && strncmp(start, "ctg", 3) == 0)
        type = CTG;
    else if (len == 2 && strncmp(start, "ln", 2) == 0)
        type = LN;
    else if (len == 3 && strncmp(start, "log", 3) == 0)
        {
            type = LOG;
            if (*parser->pos != ',')
            {
                free_tree(left);
                return NULL;
            }
            parser->pos++;
            right = parse_expression(parser);
            if (right == NULL)
            {
                free_tree(left);
                return NULL;
            }
        }
    else
        {
            free_tree(left);
            return NULL;
        }
    
    
    if (*parser->pos != ')')
    {
        free_tree(left);
        free_tree(right);
        return NULL;
    }
    parser->pos++;

    Node *root = create_node(type, left, right);
    if (root == NULL)
    {
        free_tree(left);
        free_tree(right);
    }
    return root;
}

static Node* parse_primary(Parser *parser)
{
    // numbers
    if ((*parser->pos >= '0' && *parser->pos <= '9') || *parser->pos == '.') 
    {
        char *new_pos;
        double value = strtod(parser->pos, &new_pos);
        if (new_pos == parser->pos) return NULL;
        parser->pos = new_pos;
        return create_number(value);
    }
    // constants
    else if (strncmp(parser->pos, "c_pi", 4) == 0)
    {
        parser->pos += 4;
        return create_node(C_PI, NULL, NULL);
    }
    else if (strncmp(parser->pos, "c_e", 3) == 0)
    {
        parser->pos += 3;
        return create_node(C_E, NULL, NULL);
    }
    // variables
    else if (*parser->pos >= 'a' && *parser->pos <= 'z')
    {
        const char *new_pos = parser->pos+1;
        while (*new_pos >= 'a' && *new_pos <= 'z')
            new_pos++;
        size_t len = new_pos - parser->pos;
        // but what if it is not var, but function?
        if (*new_pos == '(')
        {
            return parse_function(parser, len);
        }
        Node *new_node = create_variable(parser->pos,len);
        parser->pos = new_pos;
        return new_node;
    }
    // parentheses
    else if (*parser->pos == '(')
    {
        ++parser->pos;
        Node *tree = parse_expression(parser);
        if (tree == NULL) return NULL;
        if (*parser->pos != ')')
        {
            free_tree(tree);
            return NULL;
        }
        parser->pos++;
        return tree;
    }
    return NULL;
}

static Node* parse_unary(Parser *parser);

static Node* parse_power(Parser *parser)
{
    Node *left = parse_primary(parser);
    if (left == NULL) return NULL;
    if (*parser->pos != '^')
        return left;
    
    parser->pos++;
    Node *right = parse_unary(parser);
    if (right == NULL) 
    {
        free_tree(left);
        return NULL;
    }
    
    Node *root = create_node(POW, left, right);
    if (root == NULL) 
    {
        free_tree(left);
        free_tree(right);
    }
    return root;
}

static Node* parse_unary(Parser *parser)
{
    char op = *parser->pos;
    if (op != '~' && op != '#') return parse_power(parser);
    
    parser->pos++;
    Node *left = parse_unary(parser);
    if (left == NULL) return NULL;
    NodeType type = op == '~' ? NEG : INV;
    
    Node *root = create_node(type, left, NULL);
    if (root == NULL)
    {
        free_tree(left);
    }
    return root;
}

static Node* parse_diff(Parser *parser)
{
    Node *left = parse_unary(parser);
    if (left == NULL) return NULL;

    while (*parser->pos == '`')
    {
        parser->pos++;
        const char *old_pos = parser->pos;
        while (*parser->pos >= 'a' && *parser->pos <= 'z')
            parser->pos++;
        if (old_pos == parser->pos)
        {
            free_tree(left);
            return NULL;
        }

        char *var = malloc(sizeof(char)*(parser->pos-old_pos+1));
        if (var == NULL)
        {
            free_tree(left);
            return NULL;
        }
        memcpy(var, old_pos, parser->pos-old_pos);
        var[ parser->pos-old_pos] = '\0';
        Node *new_left = derivative(left, var);
        free_tree(left);
        free(var);
        if (new_left == NULL) return NULL;
        left = new_left;
    }
    return left;
}

static Node* parse_term(Parser *parser)
{
    Node *left = parse_diff(parser);
    if (left == NULL) return NULL;

    while (*parser->pos == '*' || *parser->pos == '/')
    {
        NodeType type = *parser->pos == '*' ? MULT : DIV;
        parser->pos++;
        Node *right = parse_diff(parser);
        if (right == NULL)
        {
            free_tree(left);
            return NULL;
        }
        Node *new_left = create_node(type, left, right);
        if (new_left == NULL)
        {
            free_tree(left);
            free_tree(right);
            return NULL;
        }
        left = new_left;
    }
    return left;
}

static Node* parse_expression(Parser *parser)
{
    Node *left = parse_term(parser);
    if (left == NULL) return NULL;

    while (*parser->pos == '+' || *parser->pos == '-')
    {
        NodeType type = *parser->pos == '+' ? ADD : SUB;
        parser->pos++;
        Node *right = parse_term(parser);
        if (right == NULL)
        {
            free_tree(left);
            return NULL;
        }
        Node *new_left = create_node(type, left, right);
        if (new_left == NULL)
        {
            free_tree(left);
            free_tree(right);
            return NULL;
        }
        left = new_left;
    }
    return left;
}

Expression* build_tree(const char *expression)
{
    if (expression == NULL) return NULL;

    Parser parser = {.pos = expression, .str = expression};
    Node *tree = parse_expression(&parser);
    if (tree == NULL) return NULL;
    if (*parser.pos != '\0')
    {
        free_tree(tree);
        return NULL;
    }
    Expression *original_and_reduced = malloc(sizeof(Expression));
    if (original_and_reduced == NULL)
    {
        free_tree(tree);
        return NULL;
    }
    original_and_reduced->original = tree;
    original_and_reduced->reduced = reduce_tree(copy_tree(tree));

    if (original_and_reduced->reduced == NULL)
    {
        free_expression(original_and_reduced);
        return NULL;
    }
    return original_and_reduced;
}


int evaluate(const Node *root, const Trie *trie, double *result)
{
    if (root == NULL || trie == NULL) return 2;
    if (result == NULL) return 7;

    if (is_const(root))
    {
        *result = get_const_value(root);
        return 0;
    }

    if (root->type == VAR)
        return trie_get(trie, root->name, result);
    
    double a, b = 0;
    int err = evaluate(root->left, trie, &a);
    if (err != 0) return err;
    if (root->right != NULL)
    {
        err = evaluate(root->right, trie, &b);
        if (err != 0) return err;
    }
    return calculate(root->type, a, b, result);
}


int get_sequence(const Node *root, int exponential,
                 double *sequence, size_t count)
{
    if (root == NULL || sequence == NULL) return 2;
    if (count == 0) return 8;

    const Node *func = root->type == NEG ? root->left : root;
    if (!exponential && func != NULL && func->type == LN)
    {
        const Node *arg = func->left;
        if (arg != NULL && (arg->type == SUB || arg->type == ADD) &&
            is_one(arg->left) && arg->right != NULL && arg->right->type == VAR &&
            strcmp(arg->right->name, "x") == 0)
        {
            double sign = root->type == NEG ? 1 : -1;
            sequence[0] = 0;
            for (size_t n = 1; n < count; n++)
            {
                if (arg->type == ADD) sign = -sign;
                sequence[n] = sign / n;
            }
            return 0;
        }
    }

    Trie *value = create_trie();
    if (value == NULL) return 3;
    int err = trie_insert(value, "x", 0);
    if (err != 0) 
    {
        free_trie(value);
        return err;
    }
    Node *copy = copy_tree(root);
    if (copy == NULL)
    {
        free_trie(value);
        return 3;
    }
    double factorial = 1;

    for (size_t i = 0; i < count; i++)
    {
        err = evaluate(copy, value, sequence+i);
        if (err != 0) break;
        sequence[i] = exponential ? sequence[i] : sequence[i] / factorial;
        if (i+1 == count) break;
        if (is_const(copy))
        {
            for (size_t j = i+1; j < count; j++)
                sequence[j] = 0;
            break;
        }

        Node *new_tree = derivative(copy, "x");
        if (new_tree == NULL)
        {
            err = 3;
            break;
        }
        free_tree(copy);
        copy = new_tree;
        factorial *= (i+1);
    }
    free_tree(copy);
    free_trie(value);
    return err;
}

int divide_series(const double *a, const double *b,
                  double *c, size_t count)
{
    if (a == NULL || b == NULL || c == NULL || b == c) return 2;
    if (count == 0) return 8;
    if (b[0] == 0 || !isfinite(b[0])) return 1;

    size_t degree = count-1;
    while (degree > 0 && b[degree] == 0)
        degree--;

    for (size_t n = 0; n < count; n++)
    {
        double sum = 0;
        for (size_t k = 1; k <= n && k <= degree; k++)
            sum += b[k] * c[n-k];

        c[n] = (a[n] - sum) / b[0];
        if (!isfinite(c[n])) return 1;
    }
    return 0;
}

int generate_sequence(const Node *root, int exponential,
                      double *sequence, size_t count, double eps)
{
    if (root == NULL || sequence == NULL) return 2;
    if (count == 0 || count >= SIZE_MAX / sizeof(double)) return 8;
    if (root->type != DIV)
        return get_sequence(root, exponential, sequence, count);
    if(eps<=0) return 9;

    double *a = malloc((count+1) * sizeof(double));
    double *b = malloc((count+1) * sizeof(double));
    if (a == NULL || b == NULL)
    {
        free(a);
        free(b);
        return 3;
    }

    int err = get_sequence(root->left, 0, a, count+1);
    if (err == 0)
        err = get_sequence(root->right, 0, b, count+1);
    if (err == 0)
    {
        if (fabs(a[0])<eps && fabs(b[0])<eps)
            err = divide_series(a+1, b+1, sequence, count);
        else
            err = divide_series(a, b, sequence, count);
    }
    free(a);
    free(b);
    if (err != 0 || !exponential) return err;

    double factorial = 1;
    for (size_t i = 1; i < count; i++)
    {
        factorial *= i;
        sequence[i] *= factorial;
        if (!isfinite(sequence[i])) return 1;
    }
    return 0;
}

int zeta_even(size_t k, double *result, double eps)
{
    if (result == NULL) return 2;
    if (k == 0 ) return 8;

    const char *func = "x/(c_e^x-1)";
    Expression *expr = build_tree(func);
    if (expr == NULL) return 3;
    double *sequence = malloc(sizeof(double)*(2*k+1));
    if (sequence == NULL)
    {
        free_expression(expr);
        return 3;
    }
    int err = generate_sequence(expr->original, 0, sequence, 2*k+1, eps);
    if (err == 0)
    {
        double sign = k % 2 ? 1 : -1;
        double pi = acos(-1.0);
        double value = sign * sequence[2*k] * pow(2*pi, 2*k) / 2;
        if (!isfinite(value)) err = 1;
        else *result = value;
    }
    free(sequence);
    free_expression(expr);
    return err;
}


int zeta_three(double epsilon, double *result, double eps)
{
    if (result == NULL) return 2;
    if (!isfinite(epsilon) || epsilon < DBL_EPSILON) return 8;

    size_t limit = 1;
    while ((1 + log(limit)) / (2.0*limit*limit) >= epsilon) //for array size
        limit *= 2;

    Expression *expr = build_tree("~ln(1-x)/(1-x)");
    if (expr == NULL) return 3;
    double *harmonic = malloc((limit+1) * sizeof(double));
    if (harmonic == NULL)
    {
        free_expression(expr);
        return 3;
    }

    int err = generate_sequence(expr->original, 0, harmonic, limit+1, eps);
    free_expression(expr);
    if (err == 0)
    {
        long double sum = 0;
        size_t n = 0;
        do
        {
            long double previous = sum;
            n++;
            sum += harmonic[n] / (2.0L*n*n);
            if (fabsl(sum - previous) < epsilon) break;
        } while (n < limit);

        long double tail = (harmonic[n]+1.0L) / n - (harmonic[n]+0.5L) / (2.0L*n*n);
        *result = sum + tail / 2;
    }
    free(harmonic);
    return err;
}

int main(void)
{
    // 31
    const char *functions[] = {
        "x/(1-x-x^2)", "(1-(1-4*x)^0.5)/(2*x)", "x/(c_e^x-1)",
        "~ln(1-x)/(1-x)", "c_e^(c_e^x-1)", "(1+sin(x))/cos(x)",
        "x/ln(1+x)", "1/(1-4*x)^0.5", "c_e^(cos(sin(x))-1)", "c_e^(~x)/(1-x)"
    };
    int exponential[] = {0, 0, 1, 0, 1, 1, 1, 0, 1, 1};
    double sequence[7];

    for (int i = 0; i < 10; i++)
    {
        printf("%d. %s\n", i+21, functions[i]);
        Expression *expr = build_tree(functions[i]);
        if (expr == NULL || generate_sequence(expr->original, exponential[i], sequence, 7,0.001) != 0)
            printf("Error");
        else
            for (int j = 0; j < 7; j++)
                printf("%g ", fabs(sequence[j]) < 1e-10 ? 0.0 : sequence[j]);

        printf("\n\n");
        free_expression(expr);
    }

    // 32
    const char *function = "x^2*y+y/y";
    Expression *expr = build_tree(function);
    if (expr == NULL) return 1;

    Node *dx = derivative(expr->original, "x");
    if (dx == NULL)
    {
        free_expression(expr);
        return 1;
    }
    printf("32. d/dx (%s)\n", function);
    print_tree(dx);
    free_tree(dx);
    free_expression(expr);


    // 33
    const char *function2 = "x^2*y+y/y";
    Expression *expr2 = build_tree(function2);
    if (expr2 == NULL) return 1;
    Trie *values = create_trie();
    double result;
    int err = trie_insert(values, "x", 2);
    if (err == 0) err = trie_insert(values, "y", 3);
    if (err == 0) err = evaluate(expr2->original, values, &result);

    printf("\n33. %s (x = 2, y = 3) = ", function2);
    if (err == 0) printf("%g\n", result);
    else printf("Error %d\n", err);

    free_trie(values);
    free_expression(expr2);
    
    // 34
    double z_result = 0;
    int k = 1;
    zeta_even(k, &z_result, 0.001);
    printf("\n34. k = %d, result = %g\n", k, z_result);

    // 35
    double epsilon = 1e-6;
    err = zeta_three(epsilon, &z_result, 0.001);
    if (err == 0) printf("\n35. zeta(3) = %.15g (epsilon = %g)\n", z_result, epsilon);
    else printf("\n35. Error %d\n", err);

    return 0;
}
