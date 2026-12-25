#include <stdio.h>
#include <math.h>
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
    NodeType type;
    if (op == '~') type = NEG;
    else if(op == '#') type = INV;
    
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


int main(void)
{
    print_tree(build_tree("(x+2)+(x+2)")->reduced);
    printf("\n\n\n\n");
    print_tree(build_tree("(x+2)+(x+2)")->original);
}
