import ply.yacc as yacc
from lexer import tokens 
import pprint
import sys

# --- Robust Graphviz Import ---
try:
    from graphviz import Digraph
except ImportError:
    Digraph = None 
    print("Warning: Graphviz not installed. AST visualization will be disabled.")

# --- 1. Grammar Precedence and Associativity (FIXED: Removed STAR from right-associative list) ---
precedence = (
    ('left', 'OR_OP'), ('left', 'AND_OP'), 
    ('nonassoc', 'EQ_OP', 'NE_OP', 'LT_OP', 'LE_OP', 'GT_OP', 'GE_OP'),
    ('left', 'LSHIFT', 'RSHIFT'), 
    ('left', 'PLUS', 'MINUS'),
    ('left', 'STAR', 'DIVIDE'), # <-- Multiplication/Division (Left Associative)
    # Pointers/Refs are right-associative, but we use %prec for STAR/AMPERSAND in unary ops
    ('right', 'UMINUS', 'NOT_OP', 'INCREMENT', 'DECREMENT', 'AMPERSAND'), # <-- FIXED: STAR removed here
)

# --- 2. Definition of Grammar Rules (Production Functions) ---

# =========================================================================
# A. TOP-LEVEL STRUCTURE (Program, Includes, Globals, Definitions)
# =========================================================================

def p_program(p):
    """
    program : top_level_list
            | library_list top_level_list
            | library_list
            | empty
    """
    if len(p) == 2:
        if p[1] is None:
            p[0] = ('PROGRAM', [], [])
        elif isinstance(p[1], list) and p[1] and p[1][0][0] == 'INCLUDE':
             p[0] = ('PROGRAM', p[1], [])
        else:
             p[0] = ('PROGRAM', [], p[1])
    elif len(p) == 3:
        p[0] = ('PROGRAM', p[1], p[2])

def p_top_level_list(p):
    """
    top_level_list : top_level_list top_level_item
                   | top_level_item
    """
    if len(p) == 3:
        p[0] = p[1] + [p[2]]
    else:
        p[0] = [p[1]]

def p_top_level_item(p):
    """
    top_level_item : function_definition
                   | global_declaration SEMI
                   | class_definition
                   | struct_definition
    """
    p[0] = p[1]

# --- Library Inclusion (Standard Recursion) ---
def p_library_list(p):
    """
    library_list : library_list include_statement
                 | include_statement
    """
    if len(p) == 3:
        p[0] = p[1] + [p[2]]
    else:
        p[0] = [p[1]]
        
def p_include_statement(p):
    """
    include_statement : INCLUDE LT_OP ID GT_OP
                      | INCLUDE STRING_LITERAL
    """
    if len(p) == 5:
        p[0] = ('INCLUDE', f'<{p[3]}>')
    else:
        p[0] = ('INCLUDE', p[2])


# --- Type System (Expanded for Pointers/References) ---

def p_type(p):
    """
    type : INT
         | FLOAT
         | CHAR
         | BOOL
         | VOID_TYPE
         | STRING_TYPE
         | ID
         | type STAR       
         | type AMPERSAND  
    """
    if len(p) == 2:
        p[0] = p[1]
    else:
        # Pointers (type *), References (type &)
        p[0] = (p[2], p[1]) 


# --- Global Declaration ---

def p_global_declaration(p):
    """
    global_declaration : type ID EQUALS expression
                       | type ID
    """
    if len(p) == 5:
        p[0] = ('GLOBAL_DECL', p[1], p[2], p[4])
    else:
        p[0] = ('GLOBAL_DECL', p[1], p[2], None)


# --- Class/Struct Definition (Simplified) ---

def p_class_definition(p):
    """
    class_definition : CLASS ID LBRACE member_list RBRACE SEMI
    """
    p[0] = ('CLASS_DEF', p[2], p[4])

def p_struct_definition(p):
    """
    struct_definition : STRUCT ID LBRACE member_list RBRACE SEMI
    """
    p[0] = ('STRUCT_DEF', p[2], p[4])

def p_member_list(p):
    """
    member_list : member_list member_item
                | member_item
                | empty
    """
    if len(p) == 3:
        p[0] = p[1] + [p[2]]
    elif len(p) == 2 and p[1] is not None:
        p[0] = [p[1]]
    else:
        p[0] = []

# FIXED: Removed inline comment to fix 'Illegal name #' error.
def p_member_item(p):
    """
    member_item : access_specifier COLON
                | declaration_statement SEMI
                | function_definition
    """
    if len(p) == 3:
        p[0] = ('ACCESS', p[1])
    else:
        p[0] = p[1]

def p_access_specifier(p):
    """
    access_specifier : PUBLIC
                     | PRIVATE
                     | PROTECTED
    """
    p[0] = p[1]


# --- Function Definition ---

def p_function_definition(p):
    """
    function_definition : type ID LPAREN parameter_list RPAREN LBRACE statement_list RBRACE
                        | type ID LPAREN RPAREN LBRACE statement_list RBRACE 
    """
    if len(p) == 9:
        p[0] = ('FUNCTION_DEF', p[1], p[2], p[4], p[7])
    elif len(p) == 8:
        p[0] = ('FUNCTION_DEF', p[1], p[2], [], p[6])

def p_parameter_list(p):
    """
    parameter_list : type ID
                   | parameter_list COMMA type ID
                   | empty
    """
    if len(p) == 3:
        p[0] = [ (p[1], p[2]) ]
    elif len(p) == 5:
        p[0] = p[1] + [ (p[3], p[4]) ]
    else:
        p[0] = []
        
# =========================================================================
# B. STATEMENT BLOCK STRUCTURE
# =========================================================================

def p_statement_list(p):
    """
    statement_list : statement_list statement
                   | statement
                   | empty
    """
    if len(p) == 3:
        p[0] = p[1] + [p[2]]
    elif p[1] is None:
        p[0] = []
    else:
        p[0] = [p[1]]

# Consolidated statement rule
def p_statement(p):
    """
    statement : declaration_statement SEMI
              | assignment_statement SEMI
              | cout_statement SEMI
              | return_statement SEMI
              | expression SEMI              
              | break_statement SEMI        
              | continue_statement SEMI     
              | block_statement              
              | p_statement_if
              | p_statement_while
              | p_statement_for
    """
    p[0] = p[1]

# Allows arbitrary statements to be wrapped in braces { ... }
def p_block_statement(p):
    """
    block_statement : LBRACE statement_list RBRACE
    """
    p[0] = ('BLOCK', p[2])


# --- Statement Components (must NOT end with SEMI here) ---

def p_declaration_statement(p):
    """
    declaration_statement : type ID EQUALS expression
                          | type ID
    """
    if len(p) == 5:
        p[0] = ('DECL', p[1], p[2], p[4])
    else:
        p[0] = ('DECL', p[1], p[2], None)

def p_assignment_statement(p):
    """
    assignment_statement : ID EQUALS expression
                         | ID PLUSEQUAL expression
                         | ID MINUSEQUAL expression
    """
    p[0] = ('ASSIGN', p[2], p[1], p[3])

def p_cout_statement(p):
    """
    cout_statement : ID SCOPE ID LSHIFT cout_chain
    """
    p[0] = ('COUT', p[5]) 

def p_cout_chain(p):
    """
    cout_chain : cout_chain LSHIFT expression
               | expression
    """
    if len(p) == 4:
        if p[1][0] == 'COUT_CHAIN':
            p[0] = ('COUT_CHAIN', p[1][1] + [p[3]])
        else:
            p[0] = ('COUT_CHAIN', [p[1], p[3]])
    else:
        p[0] = p[1]

def p_return_statement(p):
    """
    return_statement : RETURN expression
                     | RETURN
    """
    if len(p) == 3:
        p[0] = ('RETURN', p[2]) 
    else:
        p[0] = ('RETURN', ('LITERAL_NUM', 0))

def p_break_statement(p):
    """
    break_statement : BREAK
    """
    p[0] = ('BREAK',)
    
def p_continue_statement(p):
    """
    continue_statement : CONTINUE
    """
    p[0] = ('CONTINUE',)


# --- Control Flow (Block statements are now cleaner) ---

def p_statement_if(p):
    """
    p_statement_if : IF LPAREN expression RPAREN block_statement
                   | IF LPAREN expression RPAREN block_statement ELSE block_statement
    """
    if len(p) == 6:
        p[0] = ('IF', p[3], p[5])
    else: 
        p[0] = ('IF_ELSE', p[3], p[5], p[7])
        
def p_statement_while(p):
    """
    p_statement_while : WHILE LPAREN expression RPAREN block_statement
    """
    p[0] = ('WHILE', p[3], p[5])
    
def p_statement_for(p):
    """
    p_statement_for : FOR LPAREN for_init SEMI expression SEMI for_update RPAREN block_statement
    """
    p[0] = ('FOR', p[3], p[5], p[7], p[9])

def p_for_init(p):
    """
    for_init : declaration_statement
             | assignment_statement
             | empty
    """
    p[0] = p[1] if p[1] is not None else ('EMPTY',)

def p_for_update(p):
    """
    for_update : expression
               | empty
    """
    p[0] = p[1] if p[1] is not None else ('EMPTY',)

# =========================================================================
# C. EXPRESSION RULES
# =========================================================================

def p_expression_binop(p):
    """
    expression : expression PLUS expression
               | expression MINUS expression
               | expression STAR expression
               | expression DIVIDE expression
               | expression EQ_OP expression
               | expression NE_OP expression
               | expression LT_OP expression
               | expression LE_OP expression
               | expression GT_OP expression
               | expression GE_OP expression
               | expression AND_OP expression
               | expression OR_OP expression
               | expression LSHIFT expression
               | expression RSHIFT expression
    """
    p[0] = (p[2], p[1], p[3])

def p_expression_group(p):
    """
    expression : LPAREN expression RPAREN
    """
    p[0] = p[2]

def p_expression_uminus(p):
    """
    expression : MINUS expression %prec UMINUS
    """
    p[0] = ('UMINUS', p[2])

# FIXED: Removed inline comments to fix 'Illegal name #' error.
def p_expression_unary_op(p):
    """
    expression : INCREMENT ID 
               | DECREMENT ID
               | ID INCREMENT
               | ID DECREMENT
               | STAR expression %prec UMINUS     
               | AMPERSAND ID %prec AMPERSAND
    """
    if p[1] in ('++', '--'):
        p[0] = (f'PRE_{p[1]}', p[2]) 
    elif p[1] == '*':
        # Use %prec UMINUS to give dereference high precedence
        p[0] = ('DEREFERENCE', p[2])
    elif p[1] == '&':
        p[0] = ('ADDRESS_OF', p[2])
    else:
        p[0] = (f'POST_{p[2]}', p[1]) 

# --- Terminal Value Rules ---

def p_expression_number(p):
    """
    expression : NUMBER
    """
    p[0] = ('LITERAL_NUM', p[1])

def p_expression_string_literal(p):
    """
    expression : STRING_LITERAL
    """
    p[0] = ('LITERAL_STR', p[1])
    
def p_expression_id(p):
    """
    expression : ID
    """
    p[0] = ('ID_REF', p[1])

def p_empty(p):
    """
    empty :
    """
    pass

# --- 6. Error Handling ---
def p_error(p):
    # ... (Error handling logic remains the same) ...
    if p:
        data = p.lexer.lexdata
        last_cr = data.rfind('\n', 0, p.lexpos)
        if last_cr < 0: last_cr = 0
            
        line_num = p.lineno
        line_start = last_cr
        line_end = data.find('\n', line_start + 1)
        if line_end < 0: line_end = len(data)
            
        line = data[line_start:line_end].strip()
        pointer_pos = p.lexpos - line_start
        
        print("\n" + "="*50)
        print(">>> SYNTAX ERROR DETECTED <<<")
        print("="*50)
        print(f"File: <input>")
        print(f"Line {line_num}: {line}")
        print(f"{' ' * (pointer_pos)}^")
        print(f"Error Token: '{p.type}' (Value: '{p.value}')")
        print("Expected a different token or expression here.")
        print("="*50)

    else:
        print("Syntax Error: Unexpected end of file (EOF)")
    return None

# --- 7. AST Visualization Function (Unchanged) ---
def plot_ast(ast, filename="static/ast_output"):
    # ... (Keep the plot_ast function as it was) ...
    if Digraph is None:
        print("AST visualization skipped (Graphviz library not installed).")
        return 

    # --- THE HARD FIX ---
    import os
    import platform

    # 1. Define the possible paths where Graphviz might be
    possible_paths = [
        r'C:\Program Files\Graphviz\bin',
        r'C:\Program Files (x86)\Graphviz\bin',
        r'C:\Program Files\Graphviz\bin\dot.exe'
    ]
    
    found_path = None
    for p in possible_paths:
        # Check if the folder exists OR the specific dot.exe exists
        if os.path.exists(p):
            found_path = r'C:\Program Files\Graphviz\bin' if "bin" in p else p
            break

    if found_path:
        # Add to the START of the path so it's checked first
        os.environ["PATH"] = found_path + os.pathsep + os.environ["PATH"]
    else:
        print("CRITICAL: Graphviz software not found at C:\Program Files\Graphviz\bin")
        print("Please download and install from: https://graphviz.org/download/")
        return
    # ----------------------

    # Create the graph
    dot = Digraph(comment='Abstract Syntax Tree', format='png')
    
    # Force the engine to use the absolute path if necessary
    dot.engine = 'dot'
    
    node_counter = 0

    def add_node(parent_label, node):
        nonlocal node_counter
        if isinstance(node, tuple):
            label = str(node[0])
            node_id = f'node_{node_counter}'
            dot.node(node_id, label, shape='box', style='filled', fillcolor='lightblue')
            node_counter += 1
            if parent_label:
                dot.edge(parent_label, node_id)
            for child in node[1:]:
                add_node(node_id, child)
        elif isinstance(node, list):
            list_node_id = f'list_{node_counter}'
            dot.node(list_node_id, 'STMTS', shape='folder', fillcolor='lightgrey')
            node_counter += 1
            if parent_label:
                dot.edge(parent_label, list_node_id)
            for item in node:
                add_node(list_node_id, item)
        else:
            label = str(node)
            node_id = f'leaf_{node_counter}'
            dot.node(node_id, label, shape='ellipse', fillcolor='lightgreen')
            node_counter += 1
            if parent_label:
                dot.edge(parent_label, node_id)
    
    if ast:
        add_node(None, ast)
        
    try:
        # Use filename without extension, graphviz adds .png automatically
        output_path = dot.render(filename, view=False, cleanup=True)
        print(f"✅ Success! AST saved to: {output_path}")
    except Exception as e:
        print(f"❌ Error rendering: {e}")
# --- 8. Build the Parser ---
parser = yacc.yacc(debug=False)