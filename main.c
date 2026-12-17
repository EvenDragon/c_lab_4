#include <stdio.h>
#include <math.h>
#include <stdlib.h>

#include "structures.h"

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

Node* create_variable(char* name)
{
    Node *new_node = create_node(VAR, NULL, NULL);
    if (new_node==NULL) return NULL;

    new_node->name = name;
    return new_node;
}

void free_tree(Node* root)
{
    if(root==NULL) return;
    free_tree(root->left);
    free_tree(root->right);
    free(root);
}

void print_tree(Node * root)
{
    if(root->left == NULL && root->right == NULL)
    {
        
        
    }

}

int main(void)
{
    Node* root = create_node(
    ADD,
    create_node(
        MULT,
        create_number(2.),
        create_variable("x")
    ),
    create_node(
        SIN,
        create_variable("y"),
        NULL
    )
    );

    free_tree(root);
    return 0;
}