{
    open Parser

    let bigint_of_string s =
        let len = String.length s in
        if len = 0 then failwith "Invalid integer: empty string"
        else 
            let is_negative = (s.[0] = '-') in
            let sign = if is_negative then BIGNUM.BIGNUM.Neg else BIGNUM.BIGNUM.NonNeg in

            let start_idx = if is_negative then 1 else 0 in
            let rec parse_digits idx acc =
                if idx < start_idx then acc
                else
                    let digit_char = s.[idx] in
                    let digit_value = int_of_char digit_char - int_of_char '0' in
                        parse_digits (idx-1) (digit_value :: acc)
            in
            let digits = parse_digits (len - 1) [] in
            BIGNUM.BIGNUM.make sign digits

    let classify id = match id with
    | "quote" -> KQUOTE
    | "atom" -> ATOM
    | "eq" -> KEQ
    | "not" -> KNOT
    | "and" -> KAND
    | "or" -> KOR
    | "cons" -> CONS
    | "cond" -> COND
    | "lambda" -> LAMBDA
    | "label" -> LABEL
    | "defun" -> DEFUN
    | "mod" -> MOD
    | "div" -> DIVIDE
    | "t" -> TRUE
    | _ -> IDENTIFIER id

}
let digit = ['0'-'9']
let letter = ['a'-'z' 'A'-'Z']
let identifier = letter (letter | digit)* '.'? (*Only Alphanumeric names that may end in . are allowed*)

let compound_cxr = "c" ['a' 'd']+ "r" (*Compound cxr functions of the form c[ad]+r, e.g., cadr, caddr, etc.*)
let whitespace = [' ' '\t' '\n' '\r']+
let comment = ';'+ [^ '\n']* (*Comments start with ; and go until the end of the line*)
let integer = '-'? digit+ (*Integers can be negative*)


rule tokenise = parse
    | whitespace { tokenise lexbuf } (*Ignore whitespace*)
    | comment { tokenise lexbuf } (*Ignore comments*)

    | "()" { NILL }
    | '(' { LPAREN }
    | ')' { RPAREN }
    | '\'' { SQUOTE }

    (*Comparison Operators*)
    | "=/=" { NEQ }
    | ">=" { GEQ }
    | "<=" { LEQ }
    | "=" { EQUAL }
    | ">" { GT }
    | "<" { LT }

    (*Arithmetic Operators*)
    | '+' { PLUS }
    | '-' { MINUS } (* Minus followed by a number is handled in the integer rule using longest match *)
    | '*' { TIMES }

    | compound_cxr as s { CXR (String.sub s 1 (String.length s - 2)) }
    | identifier as id { classify id }

    (*Numbers*)
    | integer as num { NUM (bigint_of_string num) }

    | eof { EOF }
    | _ as err { failwith (Printf.sprintf "Unexpected character: %c" err) }
