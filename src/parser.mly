%{
open Ast
%}

%token LPAREN RPAREN SQUOTE
%token TRUE NILL
%token <BIGNUM.BIGNUM.bigint> NUM
%token PLUS MINUS TIMES DIVIDE MOD
%token EQUAL LT GT LEQ GEQ NEQ
%token KQUOTE ATOM KEQ KNOT KAND KOR
%token <string> CXR
%token CONS COND
%token LAMBDA LABEL DEFUN
%token <string> IDENTIFIER
%token EOF

%start program
%type <Ast.exp list> program

%%

program:
  list_of_expr EOF { $1 }
;

list_of_expr:
| { [] }
| expr list_of_expr { $1 :: $2 }
;

expr:
| atom_expr { A $1 }
| list_expr { $1 }
| SQUOTE expr {L [A (Sym "quote"); $2] }
;

atom_expr:
| NUM { Num $1 }
| IDENTIFIER { Ident $1 }
| symbol { Sym $1 }

list_expr:
| NILL { L [] }
| LPAREN list_of_expr RPAREN { L $2 }
;

symbol:
| TRUE { "t" }
| PLUS { "+" }
| MINUS { "-" }
| TIMES { "*" }
| DIVIDE { "div" }
| MOD { "mod" }
| EQUAL { "=" }
| LT { "<" }
| GT { ">" }
| LEQ { "<=" }
| GEQ { ">=" }
| NEQ { "=/=" }
| KQUOTE { "quote" }
| ATOM { "atom" }
| KEQ { "eq" }
| KNOT { "not" }
| KAND { "and" }
| KOR { "or" }
| CXR { "c" ^ $1 ^ "r" } /* e.g., "ad" becomes "cadr" */
| CONS { "cons" }
| COND { "cond" }
| LAMBDA { "lambda" }
| LABEL { "label" }
| DEFUN { "defun" }
;
