import ply.lex as lex
import re 

# --- 1. Define Reserved C++ Keywords (Expanded) ---
# NOTE: Removed VOID from this list as it is now defined as a type
reserved = {
    # Types and Type Modifiers
    'int': 'INT', 'float': 'FLOAT', 'double': 'DOUBLE', 'char': 'CHAR', 
    'void': 'VOID_TYPE', 'bool': 'BOOL', 'class': 'CLASS', 'struct': 'STRUCT',
    'const': 'CONST', 'static': 'STATIC',
    'string': 'STRING_TYPE', # Added std::string type
    
    # Access Specifiers
    'public': 'PUBLIC', 'private': 'PRIVATE', 'protected': 'PROTECTED',

    # Control Flow and Storage
    'if': 'IF', 'else': 'ELSE', 'while': 'WHILE', 'for': 'FOR', 
    'return': 'RETURN', 
    'break': 'BREAK', 'continue': 'CONTINUE', # Added flow control
}

# --- 2. Define the List of All Tokens (Finalized) ---
tokens = [
    # Preprocessor
    'INCLUDE', 

    # Basic Arithmetic/Pointer Operator
    'STAR', 'DIVIDE', 'EQUALS', 

    # Comparison Operators
    'EQ_OP', 'NE_OP', 'LT_OP', 'LE_OP', 'GT_OP', 'GE_OP',
    
    # Stream Operators (Input/Output)
    'LSHIFT', 'RSHIFT',
    
    # Compound Assignment and Unary Operators
    'PLUS', 'MINUS', 
    'PLUSEQUAL', 'MINUSEQUAL', 'INCREMENT', 'DECREMENT',
    'AND_OP', 'OR_OP', 'NOT_OP', 
    
    # Literals
    'NUMBER', 'STRING_LITERAL', 
    
    # Structure and Delimiters
    'ID', 'LPAREN', 'RPAREN', 'LBRACE', 'RBRACE', 'LBRACKET', 'RBRACKET',
    'SEMI', 'COMMA', 'COLON', 'DOT', 'AMPERSAND', 'SCOPE'
    
] + list(reserved.values()) 

# --- 3. Define Simple Tokens using Regular Expressions ---

# LONGEST MATCH FIRST (Critical for multi-character operators)
t_LSHIFT        = r'<<' 
t_RSHIFT        = r'>>'
t_EQ_OP         = r'=='
t_NE_OP         = r'!='
t_LE_OP         = r'<='
t_GE_OP         = r'>='
t_PLUSEQUAL     = r'\+='
t_MINUSEQUAL    = r'-='
t_INCREMENT     = r'\+\+'
t_DECREMENT     = r'--'
t_AND_OP        = r'&&'
t_OR_OP         = r'\|\|'
t_SCOPE         = r'::'
t_NOT_OP        = r'!'
t_INCLUDE       = r'\#include' # Added preprocessor directive

# Delimiters and Punctuation
t_LPAREN        = r'\('
t_RPAREN        = r'\)'
t_LBRACE        = r'\{'
t_RBRACE        = r'\}'
t_LBRACKET      = r'\['
t_RBRACKET      = r'\]'
t_SEMI          = r';'
t_COMMA         = r','
t_COLON         = r':'
t_DOT           = r'\.'
t_EQUALS        = r'=' 
t_DIVIDE        = r'/'

# SINGLE CHAR OPERATORS: MUST come after their compound versions
t_AMPERSAND     = r'&' # Reference / Bitwise AND
t_STAR          = r'\*' # Pointer / Multiplication
t_PLUS          = r'\+'
t_MINUS         = r'\-'
t_LT_OP         = r'<'
t_GT_OP         = r'>'

# --- 4. Define Complex Tokens using Functions ---

def t_STRING_LITERAL(t):
    r'"[^"\n]*"'
    return t

def t_NUMBER(t):
    r'\d+(\.\d+)?([eE][+-]?\d+)?' 
    if '.' in t.value or 'e' in t.value or 'E' in t.value:
        t.value = float(t.value)
    else:
        t.value = int(t.value)
    return t

def t_ID(t):
    r'[a-zA-Z_][a-zA-Z_0-9]*'
    # Check for reserved words
    t.type = reserved.get(t.value, 'ID')
    return t

# --- 5. Comment and Ignore Rules ---

def t_COMMENT(t):
    r'/\*(.|\n)*?\*/ | //.*'
    t.lexer.lineno += t.value.count('\n')
    pass

def t_newline(t):
    r'\n+'
    t.lexer.lineno += len(t.value)

t_ignore = ' \t'

# --- 6. Error Handling Rule ---
def t_error(t):
    print(f"Illegal character '{t.value[0]}' at line {t.lexer.lineno}")
    t.lexer.skip(1)

# --- 7. Build the Lexer ---
lexer = lex.lex()

