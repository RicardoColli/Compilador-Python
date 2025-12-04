import ply.lex as lex
import ply.yacc as yacc
from sympy import symbols, sympify

# -------------------------------------------------------
# LEXER
# -------------------------------------------------------

tokens = (
    'ID',
    'NUMBER',
    'PLUS', 'MINUS', 'TIMES', 'DIV', 'POW',
    'EQUAL',
    'LPAREN', 'RPAREN',
    'ATRIBUIR', 'MOSTRAR', 'DERIVAR', 'INTEGRAR',
    'TAC', 'LLVM'
)

t_PLUS   = r'\+'
t_MINUS  = r'-'
t_TIMES  = r'\*'
t_DIV    = r'/'
t_POW    = r'\^'
t_EQUAL  = r'='
t_LPAREN = r'\('
t_RPAREN = r'\)'

reserved = {
    'atribuir': 'ATRIBUIR',
    'mostrar': 'MOSTRAR',
    'derivar': 'DERIVAR',
    'integrar': 'INTEGRAR',
    'tac': 'TAC',
    'llvm': 'LLVM'
}

def t_ID(t):
    r'[a-zA-Z_][a-zA-Z0-9_]*'
    t.type = reserved.get(t.value, 'ID')
    return t

def t_NUMBER(t):
    r'\d+(\.\d+)?'
    t.value = float(t.value)
    return t

t_ignore = ' \t\r'

def t_error(t):
    print(f"Caractere ilegal: {t.value[0]}")
    t.lexer.skip(1)

lexer = lex.lex()

# -------------------------------------------------------
# PARSER
# -------------------------------------------------------

precedence = (
    ('left', 'PLUS', 'MINUS'),
    ('left', 'TIMES', 'DIV'),
    ('right', 'POW'),
    ('right', 'UMINUS'),
)

variables = {}

def p_comando_atr(p):
    "comando : ATRIBUIR ID EQUAL expressao"
    variables[p[2]] = p[4]
    print(f"{p[2]} = {p[4]} (armazenado)")

def p_comando_mostrar(p):
    "comando : MOSTRAR expressao"
    print(p[2])

def p_comando_derivar(p):
    "comando : DERIVAR ID"
    if p[2] not in variables:
        print("Variável não encontrada.")
        return
    x = symbols('x')
    print(variables[p[2]].diff(x))

def p_comando_integrar(p):
    "comando : INTEGRAR ID"
    if p[2] not in variables:
        print("Variável não encontrada.")
        return
    x = symbols('x')
    print(variables[p[2]].integrate(x))

def p_comando_tac(p):
    "comando : TAC ID"
    gerar_TAC(variables.get(p[2], None))

def p_comando_llvm(p):
    "comando : LLVM ID"
    gerar_LLVM(variables.get(p[2], None))

# Expressões ----------------------------------

def p_expressao_binaria(p):
    '''expressao : expressao PLUS expressao
                 | expressao MINUS expressao
                 | expressao TIMES expressao
                 | expressao DIV expressao
                 | expressao POW expressao'''
    op = p[2].replace("^", "**")
    p[0] = sympify(f"({p[1]}) {op} ({p[3]})")

def p_expressao_uminus(p):
    "expressao : MINUS expressao %prec UMINUS"
    p[0] = -p[2]

def p_expressao_group(p):
    "expressao : LPAREN expressao RPAREN"
    p[0] = p[2]

def p_expressao_num(p):
    "expressao : NUMBER"
    p[0] = p[1]

def p_expressao_id(p):
    "expressao : ID"
    p[0] = symbols(p[1])

def p_error(p):
    if p:
        print(f"Erro de sintaxe perto de '{p.value}'")
    else:
        print("Erro de sintaxe no fim da entrada.")

parser = yacc.yacc()

# -------------------------------------------------------
# TAC (Três Endereços)
# -------------------------------------------------------

def gerar_TAC(expr):
    if expr is None:
        print("Variável não encontrada.")
        return

    tac_lines = []
    counter = 1

    def walk(e):
        nonlocal counter
        if e.is_Number:
            name = f"t{counter}"; counter += 1
            tac_lines.append((name, "const", float(e)))
            return name

        if e.is_Symbol:
            return str(e)

        if e.is_Add:
            a = walk(e.args[0])
            b = walk(e.args[1])
            name = f"t{counter}"; counter += 1
            tac_lines.append((name, "add", a, b))
            return name

        if e.is_Mul:
            a = walk(e.args[0])
            b = walk(e.args[1])
            name = f"t{counter}"; counter += 1
            tac_lines.append((name, "mul", a, b))
            return name

        if e.is_Pow:
            a = walk(e.args[0])
            b = walk(e.args[1])
            name = f"t{counter}"; counter += 1
            tac_lines.append((name, "pow", a, b))
            return name

    walk(expr)

    print("TAC:")
    for line in tac_lines:
        print(line)

# -------------------------------------------------------
# LLVM IR
# -------------------------------------------------------

def gerar_LLVM(expr):
    if expr is None:
        print("Variável não encontrada.")
        return

    ir = []
    counter = 1

    def walk(e):
        nonlocal counter
        if e.is_Number:
            name = f"t{counter}"; counter += 1
            ir.append((name, "const", float(e)))
            return name

        if e.is_Symbol:
            return "%x"

        if e.is_Add:
            a = walk(e.args[0])
            b = walk(e.args[1])
            name = f"t{counter}"; counter += 1
            ir.append((name, "add", a, b))
            return name

        if e.is_Mul:
            a = walk(e.args[0])
            b = walk(e.args[1])
            name = f"t{counter}"; counter += 1
            ir.append((name, "mul", a, b))
            return name

        if e.is_Pow:
            a = walk(e.args[0])
            b = walk(e.args[1])
            name = f"t{counter}"; counter += 1
            ir.append((name, "pow", a, b))
            return name

    walk(expr)

    print("\nLLVM IR:")
    print("; ModuleID = 'compute_module'")
    print("declare double @pow(double, double)")
    print("define double @compute(double %x) {")
    print("entry:")

    for inst in ir:
        name, op = inst[0], inst[1]

        if op == "const":
            print(f"  %{name} = fadd double 0.0, {inst[2]}")
        elif op == "add":
            print(f"  %{name} = fadd double %{inst[2]}, %{inst[3]}")
        elif op == "mul":
            print(f"  %{name} = fmul double %{inst[2]}, %{inst[3]}")
        elif op == "pow":
            print(f"  %{name} = call double @pow(double %{inst[2]}, double %{inst[3]})")

    print(f"  ret double %{ir[-1][0]}")
    print("}")

# -------------------------------------------------------
# LOOP INTERATIVO
# -------------------------------------------------------

print("exemplo de teste:")
print("  atribuir y = x^2 + 3*x")
print("  tac y")
print("  llvm y")
print("'sair'.\n")

while True:
    entrada = input(">> ").strip()
    if entrada == "sair":
        break
    parser.parse(entrada)
