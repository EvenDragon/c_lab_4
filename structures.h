#include <stddef.h>

typedef enum
{
    NUM,
    VAR,
    C_PI,
    C_E,

    ADD,
    SUB,
    MULT,
    DIV,
    POW,

    NEG,
    INV,
    DIFF,

    SIN,
    COS,
    TG,
    CTG,
    LOG,
    LN  
} NodeType;

typedef struct Node Node;
struct Node
{
    NodeType type;
    double value;
    char* name;
    struct Node * left;
    struct Node * right;
};

typedef struct Parser Parser;
struct Parser
{
    const char *str;
    const char *pos;
};

typedef struct Trie Trie;
struct Trie
{
    Trie *children[26];
    double value;
    int has_value;
};

typedef struct
{
    Node *original;
    Node *reduced;
} Expression;