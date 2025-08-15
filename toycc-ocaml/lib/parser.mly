
%{ 
  open Ast
%}

%token <string> ID
%token <int> NUMBER
%token INT VOID IF ELSE WHILE BREAK CONTINUE RETURN
%token PLUS MINUS STAR SLASH PERCENT
%token LT GT LE GE EQ NEQ
%token LAND LOR NOT
%token ASSIGN SEMI COMMA
%token LPAREN RPAREN LBRACE RBRACE
%token EOF

%left LOR
%left LAND
%left EQ NEQ
%left LT LE GT GE
%left PLUS MINUS
%left STAR SLASH PERCENT
%right NOT
%right UPLUS UMINUS

%start compunit
%type <Ast.compunit> compunit

%%

compunit:
  | funcs EOF { $1 }
;

funcs:
  | func { [$1] }
  | funcs func { $1 @ [$2] }
;

func:
  | type_spec ID LPAREN params_opt RPAREN block
      { { rett = $1; fname = $2; params = $4; body = $6 } }
;

type_spec:
  | INT { TInt }
  | VOID { TVoid }
;

params_opt:
  | /* empty */ { [] }
  | params { $1 }
;

params:
  | param { [$1] }
  | params COMMA param { $1 @ [$3] }
;

param:
  | INT ID { { pname = $2 } }
;

block:
  | LBRACE stmts RBRACE { SBlock $2 }
;

stmts:
  | /* empty */ { [] }
  | stmts stmt { $1 @ [$2] }
;

stmt:
  | SEMI { SEmpty }
  | expr SEMI { SExpr $1 }
  | ID ASSIGN expr SEMI { SAssign ($1, $3) }
  | INT ID ASSIGN expr SEMI { SDecl ($2, $4) }
  | IF LPAREN expr RPAREN stmt else_opt
      { SIf ($3, $5, $6) }
  | WHILE LPAREN expr RPAREN stmt
      { SWhile ($3, $5) }
  | BREAK SEMI { SBreak }
  | CONTINUE SEMI { SContinue }
  | RETURN SEMI { SReturn None }
  | RETURN expr SEMI { SReturn (Some $2) }
  | block { $1 }
;

else_opt:
  | /* empty */ { None }
  | ELSE stmt { Some $2 }
;

expr:
  | l_or_expr { $1 }
;

l_or_expr:
  | l_and_expr { $1 }
  | l_or_expr LOR l_and_expr { EBin (Or, $1, $3) }
;

l_and_expr:
  | rel_expr { $1 }
  | l_and_expr LAND rel_expr { EBin (And, $1, $3) }
;

rel_expr:
  | add_expr { $1 }
  | rel_expr LT add_expr { EBin (Lt, $1, $3) }
  | rel_expr GT add_expr { EBin (Gt, $1, $3) }
  | rel_expr LE add_expr { EBin (Le, $1, $3) }
  | rel_expr GE add_expr { EBin (Ge, $1, $3) }
  | rel_expr EQ add_expr { EBin (Eq, $1, $3) }
  | rel_expr NEQ add_expr { EBin (Neq, $1, $3) }
;

add_expr:
  | mul_expr { $1 }
  | add_expr PLUS mul_expr { EBin (Add, $1, $3) }
  | add_expr MINUS mul_expr { EBin (Sub, $1, $3) }
;

mul_expr:
  | unary_expr { $1 }
  | mul_expr STAR unary_expr { EBin (Mul, $1, $3) }
  | mul_expr SLASH unary_expr { EBin (Div, $1, $3) }
  | mul_expr PERCENT unary_expr { EBin (Mod, $1, $3) }
;

unary_expr:
  | primary_expr { $1 }
  | PLUS unary_expr %prec UPLUS { EUn (Pos, $2) }
  | MINUS unary_expr %prec UMINUS { EUn (Neg, $2) }
  | NOT unary_expr { EUn (Not, $2) }
;

primary_expr:
  | ID { EVar $1 }
  | NUMBER { EInt $1 }
  | LPAREN expr RPAREN { EParen $2 }
  | ID LPAREN args_opt RPAREN { ECall ($1, $3) }
;

args_opt:
  | /* empty */ { [] }
  | args { $1 }
;

args:
  | expr { [$1] }
  | args COMMA expr { $1 @ [$3] }
;
