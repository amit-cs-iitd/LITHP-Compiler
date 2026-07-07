type token =
  | LPAREN | RPAREN (*Parentheses*)
  | SQUOTE (* Single Quote --> (') *)

  | TRUE
  | NILL (*Empty List and False*)
  | NUM of BIGNUM.BIGNUM.bigint (*Numbers*)

  | PLUS | MINUS | TIMES | DIVIDE | MOD (*Arithmetic Operators*)
  | EQUAL | LT | GT | LEQ | GEQ | NEQ (*Comparison Operators*)

  (*Keywords*)
  | KQUOTE
  | ATOM
  | KEQ (*Keyword EQ*)
  | KNOT
  | KAND
  | KOR
  | CXR of string (*X = any combination of A and D*)
  | CONS | COND

  | LAMBDA | LABEL | DEFUN (*Functions and Definitions*)
  | IDENTIFIER of string (*Identifiers of functions*)

  | EOF
