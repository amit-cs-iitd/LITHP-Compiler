type atom =
  | Num of BIGNUM.BIGNUM.bigint
  | Ident of string
  | Sym of string

type exp =
  | A of atom
  | L of exp list
