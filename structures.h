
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
    const char* name;
    struct Node * left;
    struct Node * right;
};
