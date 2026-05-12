import ply.lex as lex
import ply.yacc as yacc
import json

# -----------------------------------
# LEXICAL ANALYSIS
# -----------------------------------

reserved = {
    'int': 'INT',
    'float': 'FLOAT',
    'if': 'IF',
    'else': 'ELSE',
    'while': 'WHILE',
    'print': 'PRINT'
}

tokens = [
    'ID', 'NUMBER',
    'PLUS', 'MINUS', 'TIMES', 'DIVIDE',
    'EQUALS',
    'LPAREN', 'RPAREN',
    'LBRACE', 'RBRACE',
    'SEMICOLON',
    'LT', 'GT', 'LE', 'GE', 'EQ', 'NE',
    'LBRACKET', 'RBRACKET',
] + list(reserved.values())

# Operators

t_PLUS = r'\+'
t_MINUS = r'-'
t_TIMES = r'\*'
t_DIVIDE = r'/'
t_EQUALS = r'='
t_LPAREN = r'\('
t_RPAREN = r'\)'
t_LBRACE = r'\{'
t_RBRACE = r'\}'
t_SEMICOLON = r';'
t_LE = r'<='
t_GE = r'>='
t_EQ = r'=='
t_NE = r'!='
t_LT = r'<'
t_GT = r'>'
t_LBRACKET = r'\['
t_RBRACKET = r'\]'

# Ignore spaces and tabs

t_ignore = ' \t'

# Identifier

def t_ID(t):
    r'[a-zA-Z_][a-zA-Z0-9_]*'
    t.type = reserved.get(t.value, 'ID')
    return t
# Number

def t_NUMBER(t):
    r'\d+(\.\d+)?'
    if '.' in t.value:
        t.value = float(t.value)
    else:
        t.value = int(t.value)
    return t

# Newline

def t_newline(t):
    r'\n+'
    t.lexer.lineno += len(t.value)

# Error handling

def t_error(t):

    msg = f"Invalid character '{t.value[0]}'"

    print(f"Lexical Error: {msg}")

    stop_compilation("Lexical Error", msg)
    t.lexer.skip(1)

lexer = lex.lex()

# -----------------------------------
# SYMBOL TABLE
# -----------------------------------

symbol_table = {}
variable_values = {}

# -----------------------------------
# ERROR HANDLING
# -----------------------------------

compilation_error = False
error_type = ""
error_message = ""

# -----------------------------------
# PARSE TREE
# -----------------------------------

parse_tree = []

# -----------------------------------
# SEMANTIC TREE
# -----------------------------------

semantic_tree = []

# -----------------------------------
# STOP COMPILATION
# -----------------------------------

def stop_compilation(err_type, message):

    global compilation_error
    global error_type
    global error_message

    compilation_error = True
    error_type = err_type
    error_message = message

    raise Exception("Compilation Stopped")

# -----------------------------------
# INTERMEDIATE CODE
# -----------------------------------

three_address_code = []
quadruples=[]
temp_count = 0
label_count = 0


def new_temp():
    global temp_count
    temp_count += 1
    return f"t{temp_count}"


def new_label():
    global label_count
    label_count += 1
    return f"L{label_count}"

# -----------------------------------
# PARSER
# -----------------------------------

precedence = (
    ('left', 'PLUS', 'MINUS'),
    ('left', 'TIMES', 'DIVIDE')
)

# Program

def p_program(p):
    '''program : statements'''
    
    global parse_tree
    parse_tree = p[1]

    print("\nParsing Completed Successfully")

# Multiple statements

def p_statements_multiple(p):
    '''statements : statements statement'''
    
    p[0] = p[1] + [p[2]]


def p_statements_single(p):
    '''statements : statement'''
    
    p[0] = [p[1]]


# Semantic Analysis: Variable Declaration

def p_statement_decl(p):
    '''
    statement : INT ID SEMICOLON
              | FLOAT ID SEMICOLON
              | INT ID EQUALS expression SEMICOLON
              | FLOAT ID EQUALS expression SEMICOLON
    '''

    global semantic_tree

    var_type = p[1]
    var_name = p[2]

    if var_name in symbol_table:

        msg = f"Variable '{var_name}' already declared"

        print(f"Semantic Error: {msg}")

        stop_compilation("Semantic Error", msg)

    symbol_table[var_name] = var_type

    # Declaration without initialization
    if len(p) == 4:

        variable_values[var_name] = None

        semantic_node = (
            "DECLARATION",
            ("TYPE", var_type),
            ("VARIABLE", var_name)
        )

    # Declaration with initialization
    else:

        variable_values[var_name] = p[4]

        three_address_code.append(
            f"{var_name} = {p[4]}"
        )

        quadruples.append([
            '=',
            p[4],
            '-',
            var_name
        ])

        semantic_node = (
            "DECLARATION_ASSIGN",
            ("TYPE", var_type),
            ("VARIABLE", var_name),
            ("VALUE", p[4])
        )

    semantic_tree.append(semantic_node)

    p[0] = semantic_node

def p_statement_array_decl(p):
    '''
    statement : INT ID LBRACKET NUMBER RBRACKET SEMICOLON
              | FLOAT ID LBRACKET NUMBER RBRACKET SEMICOLON
    '''

    var_type = p[1]
    var_name = p[2]
    size = p[4]

    if var_name in symbol_table:

        msg = f"Array '{var_name}' already declared"

        print(f"Semantic Error: {msg}")

        stop_compilation("Semantic Error", msg)

    symbol_table[var_name] = f"{var_type}[]"

    variable_values[var_name] = [None] * size

    semantic_tree.append((
        "ARRAY_DECLARATION",
        ("TYPE", var_type),
        ("ARRAY", var_name),
        ("SIZE", size)
    ))

    p[0] = ("ARRAY_DECLARATION", var_name)

# Assignment

# Semantic Analysis: Assignment + Type Checking

def p_statement_assign(p):
    '''
    statement : ID EQUALS expression SEMICOLON
    '''

    global semantic_tree

    var_name = p[1]
    expr_value = p[3]

    # Undeclared variable
    if var_name not in symbol_table:

        semantic_node = (
            "SEMANTIC_ERROR",
            f"Variable '{var_name}' not declared"
        )

        semantic_tree.append(semantic_node)

        msg = f"Variable '{var_name}' not declared"
        print(f"Semantic Error: {msg}")
        stop_compilation("Semantic Error", msg)

    var_type = symbol_table[var_name]

    # Type checking
    try:
        if var_type == 'int' and '.' in str(expr_value):

            semantic_node = (
                "TYPE_MISMATCH",
                ("VARIABLE", var_name),
                ("EXPECTED", "int"),
                ("FOUND", "float")
            )

            semantic_tree.append(semantic_node)

            msg = f"Cannot assign float to int variable '{var_name}'"

            print(f"Type Mismatch Error: {msg}")

            stop_compilation("Type Mismatch Error", msg)

    except:
        pass

    variable_values[var_name] = expr_value

    semantic_node = (
        "ASSIGNMENT",
        ("VARIABLE", var_name),
        ("VALUE", expr_value),
        ("STATUS", "VALID")
    )

    semantic_tree.append(semantic_node)

    three_address_code.append(f"{var_name} = {expr_value}")

    quadruples.append([
        '=',
        expr_value,
        '-',
        var_name
    ])

    p[0] = ("ASSIGN", var_name, p[3])

def p_statement_array_assign(p):
    '''
    statement : ID LBRACKET expression RBRACKET EQUALS expression SEMICOLON
    '''

    array_name = p[1]
    index = p[3]
    value = p[6]

    if array_name not in symbol_table:

        msg = f"Array '{array_name}' not declared"

        print(f"Semantic Error: {msg}")

        stop_compilation("Semantic Error", msg)

    three_address_code.append(
        f"{array_name}[{index}] = {value}"
    )

    quadruples.append([
        "[]=",
        index,
        value,
        array_name
    ])

    p[0] = (
        "ARRAY_ASSIGN",
        array_name,
        index,
        value
    )
# Print statement

def p_statement_print(p):
    '''
    statement : PRINT LPAREN expression RPAREN SEMICOLON
    '''

    three_address_code.append(
        f"print {p[3]}"
    )

    p[0] = ("PRINT", p[3])
# If statement

# If-Else statement

def p_statement_if(p):
    '''
    statement : IF LPAREN condition RPAREN LBRACE statements RBRACE
              | IF LPAREN condition RPAREN LBRACE statements RBRACE ELSE LBRACE statements RBRACE
    '''

    if len(p) == 8:
        label = new_label()

        three_address_code.append(f"IF {p[3]} GOTO {label}")
        three_address_code.append(f"{label}:")


    else:
        label1 = new_label()
        label2 = new_label()

        three_address_code.append(f"IF {p[3]} GOTO {label1}")
        three_address_code.append(f"GOTO {label2}")

        three_address_code.append(f"{label1}:")
        three_address_code.append(f"{label2}:")
    if len(p) == 8:
        p[0] = ("IF", p[3], p[6])

    else:
        p[0] = ("IF_ELSE", p[3], p[6], p[10])

# While loop

def p_statement_while(p):
    '''statement : WHILE LPAREN condition RPAREN LBRACE statements RBRACE'''

    start_label = new_label()
    end_label = new_label()

    three_address_code.append(f"{start_label}:")
    three_address_code.append(f"IF NOT {p[3]} GOTO {end_label}")
    three_address_code.append(f"GOTO {start_label}")
    three_address_code.append(f"{end_label}:")

    p[0] = ("WHILE", p[3], p[6])

# Conditions

def p_condition(p):
    '''condition : expression LT expression
                 | expression GT expression
                 | expression LE expression
                 | expression GE expression
                 | expression EQ expression
                 | expression NE expression'''

    p[0] = f"{p[1]} {p[2]} {p[3]}"


# Binary operations

def p_expression_binop(p):
    '''
    expression : expression PLUS expression
              | expression MINUS expression
              | expression TIMES expression
              | expression DIVIDE expression
    '''

    temp = new_temp()

    three_address_code.append(
        f"{temp} = {p[1]} {p[2]} {p[3]}"
    )

    quadruples.append([
        p[2],
        p[1],
        p[3],
        temp
    ])

    p[0] = temp

# Number
def p_expression_number(p):
    '''expression : NUMBER'''
    p[0] = p[1]

# Identifier

# Semantic Analysis: Identifier Checking



def p_expression_id(p):
    '''
    expression : ID
    '''

    global semantic_tree

    if p[1] not in symbol_table:

        semantic_node = (
            "SEMANTIC_ERROR",
            f"Variable '{p[1]}' not declared"
        )

        semantic_tree.append(semantic_node)

        msg = f"Variable '{p[1]}' not declared"

        print(f"Semantic Error: {msg}")

        stop_compilation("Semantic Error", msg)

    elif variable_values[p[1]] is None:

        semantic_node = (
            "SEMANTIC_WARNING",
            f"Variable '{p[1]}' used before assignment"
        )

        semantic_tree.append(semantic_node)

        print(f"Semantic Warning: Variable '{p[1]}' used before assignment")

    else:

        semantic_node = (
            "VARIABLE_USAGE",
            ("VARIABLE", p[1]),
            ("STATUS", "VALID")
        )

        semantic_tree.append(semantic_node)

    p[0] = p[1]

def p_expression_array_access(p):
    '''
    expression : ID LBRACKET expression RBRACKET
    '''

    array_name = p[1]
    index = p[3]

    if array_name not in symbol_table:

        msg = f"Array '{array_name}' not declared"

        print(f"Semantic Error: {msg}")

        stop_compilation("Semantic Error", msg)

    temp = new_temp()

    three_address_code.append(
        f"{temp} = {array_name}[{index}]"
    )

    quadruples.append([
        "=[]",
        array_name,
        index,
        temp
    ])

    p[0] = temp

# Parenthesis

def p_expression_group(p):
    '''expression : LPAREN expression RPAREN'''
    p[0] = p[2]

# Syntax error

def p_error(p):

    if p:

        msg = f"Syntax Error near '{p.value}'"

        print(msg)

        stop_compilation("Syntax Error", msg)

    else:

        msg = "Syntax Error at EOF"

        print(msg)

        stop_compilation("Syntax Error", msg)

parser = yacc.yacc()


# -----------------------------------
# TREE PRINTING
# -----------------------------------

def print_tree(node, indent="", last=True):

    if isinstance(node, list):

        for i, item in enumerate(node):
            print_tree(item, "", i == len(node) - 1)

        return

    connector = "└── " if last else "├── "

    if isinstance(node, tuple):

        print(indent + connector + str(node[0]))

        indent += "    " if last else "│   "

        for i, child in enumerate(node[1:]):
            print_tree(child, indent, i == len(node[1:]) - 1)

    else:

        print(indent + connector + str(node))

def print_table(headers, rows):
    # Calculate column widths
    col_widths = [len(h) for h in headers]
    for row in rows:
        for i, cell in enumerate(row):
            col_widths[i] = max(col_widths[i], len(str(cell)))

    # Build border line
    border = "+" + "+".join("-" * (w + 2) for w in col_widths) + "+"

    # Print header
    print(border)
    header_row = "|" + "|".join(f" {h:<{w}} " for h, w in zip(headers, col_widths)) + "|"
    print(header_row)
    print(border)

    # Print rows
    for row in rows:
        row_line = "|" + "|".join(f" {str(cell):<{w}} " for cell, w in zip(row, col_widths)) + "|"
        print(row_line)
    print(border)


# -----------------------------------
# MAIN DRIVER
# -----------------------------------

if __name__ == '__main__':

    file_name = input("Enter Mini-C source file name: ")

    with open(file_name, 'r') as file:
        data = file.read()

    print("\n===== SOURCE CODE =====")
    print(data)

    print("\n===== TOKENS =====")

    lexer.input(data)

    while True:
        tok = lexer.token()
        if not tok:
            break
        print(tok)




    print("\n===== PARSING =====")

    try:

        parser.parse(data)

    except Exception:

        print("\n=================================")
        print("      COMPILATION STOPPED")
        print("=================================")

        print(f"Error Type    : {error_type}")
        print(f"Error Message : {error_message}")

        exit()

    print("\n===== PARSE TREE =====")
    print_tree(parse_tree)

    print("\n===== SEMANTIC TREE =====")
    print_tree(semantic_tree)

    print("\n===== SYMBOL TABLE =====")
    headers = ["Variable", "Type", "Value"]
    rows = [(var, symbol_table[var], variable_values[var]) for var in symbol_table]
    print_table(headers, rows)


    print("\n===== THREE ADDRESS CODE =====")

    for line in three_address_code:
        print(line)


    print("\n===== QUADRUPLES =====")
    headers = ["Operator", "Arg1", "Arg2", "Result"]
    rows = quadruples
    print_table(headers, rows)



    
output = {
    "symbol_table": [],
    "three_address_code": three_address_code,
    "quadruples": []
}

# Symbol Table
for var in symbol_table:
    output["symbol_table"].append({
        "variable": var,
        "type": symbol_table[var],
        "value": variable_values[var]
    })

# Quadruples
for quad in quadruples:
    output["quadruples"].append({
        "operator": quad[0],
        "arg1": quad[1],
        "arg2": quad[2],
        "result": quad[3]
    })

print("\n===== JSON OUTPUT =====")
print(json.dumps(output, indent=4))
