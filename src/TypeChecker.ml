(** LITHP Type Checker with Overloading
    
    This module implements a type checker for LITHP that handles:
    - Multiple possible types for expressions (weak typing)
    - Context-dependent type resolution
    - Function types with lambda, label, and defun
    
    DESIGN DECISIONS =>
    1. The empty list () has both TBool and TList(0) types
    2. Quoted atoms have type TAny (can be used anywhere)
    3. cond branches must have Bool as first element
    4. We chose WEAKER typing: cond branches can return different types
    5. Function application infers return type from body
*)

open Ast
open Type

exception TypeCheckError of string (* Exception for type errors *)

let rec lookup_env (env : type_env) (name : string) : lithp_type option = (* lookup variable type in environment *)
  match env with
  | [] -> None
  | (n, t) :: rest -> if n = name then Some t else lookup_env rest name

let extend_env (env : type_env) (bindings : (string * lithp_type) list) : type_env = (* extend environment with new bindings *)
  bindings @ env

let rec count_list_elements = function (* count list length in AST *)
  | L elems -> List.length elems
  | A _ -> 1

let all_satisfy pred lst = (* check if all elements in a list satisfy a predicate *)
  List.for_all pred lst

let flatten_types (results : type_result list) : type_result = (* flatten type results *)
  let rec aux acc = function
    | [] -> TypeOk acc
    | TypeOk types :: rest -> aux (acc @ types) rest
    | TypeError msg :: _ -> TypeError msg
  in
  aux [] results

let unique_types types = (* remove duplicate types from list *)
  let rec aux seen = function
    | [] -> List.rev seen
    | t :: rest ->
        if List.exists (type_equal t) seen then aux seen rest
        else aux (t :: seen) rest
  in
  aux [] types

let rec strict_type_equal t1 t2 = (* strict equality for eq: TAny only matches TAny, not every type *)
  match t1, t2 with
  | TInt, TInt -> true
  | TBool, TBool -> true
  | TList n1, TList n2 -> n1 = n2
  | TFun (args1, ret1), TFun (args2, ret2) ->
      List.length args1 = List.length args2 &&
      List.for_all2 strict_type_equal args1 args2 &&
      strict_type_equal ret1 ret2
  | TAtom, TAtom -> true
  | TAny, TAny -> true
  | _ -> false

let rec infer_type (env : type_env) (expr : exp) : type_result = (* main type inference function *)
  match expr with
  (* Atoms *)
  | A (Num _) -> TypeOk [TInt]
  | A (Ident name) ->
      (match lookup_env env name with
       | Some t -> TypeOk [t]
       | None -> TypeOk [TAny]) (* Unknown identifier treated as Any *)
  | A (Sym "t") -> TypeOk [TBool]
  | A (Sym _) -> TypeOk [TAtom]
  
  | L [] -> TypeOk [TBool; TList 0] (* Empty list: has both Bool and List(0) types *)
  | L [A (Sym "quote"); quoted] -> infer_quoted_type quoted (* Quote expression *)
  
  | L [A (Sym "atom"); arg] -> (* Atom check: (atom x) -> Bool *)
      (match infer_type env arg with
       | TypeOk _ -> TypeOk [TBool]
       | TypeError msg -> TypeError msg)
  
  | L [A (Sym "eq"); arg1; arg2] -> (* Eq check: (eq x y) -> Bool, requires same type *)
      (match infer_type env arg1, infer_type env arg2 with
       | TypeOk types1, TypeOk types2 ->
            let can_eq = List.exists (fun t1 -> (* At least one same type must be shared *)
              List.exists (fun t2 -> strict_type_equal t1 t2) types2
            ) types1 in
            if can_eq then TypeOk [TBool]
            else TypeError "eq: arguments must have the same type"
       | TypeError msg, _ -> TypeError msg
       | _, TypeError msg -> TypeError msg)
  | L (A (Sym "quote") :: _) -> TypeError "quote: requires exactly 1 argument"
  | L (A (Sym "atom") :: _) -> TypeError "atom: requires exactly 1 argument"
  | L (A (Sym "eq") :: _) -> TypeError "eq: requires exactly 2 arguments"
  
  | L [A (Sym s); arg] when is_cxr_op s && String.length s >= 3 ->
      infer_cxr_type env s arg (* Car: (car lst) where lst : List(n) *)
  | L [A (Sym "cons"); elem; lst] -> (* Cons: (cons x lst) -> List(n+1) *)
      (match infer_type env lst with
       | TypeOk types ->
            let list_types = List.filter_map (function
              | TList n -> Some (TList (n + 1))
              | _ -> None
            ) types in
            if list_types = [] then TypeError "cons: second argument must be a list"
            else TypeOk (unique_types list_types)
       | TypeError msg -> TypeError msg)
  | L (A (Sym "cons") :: _) -> TypeError "cons: requires exactly 2 arguments"
  
  
  | L (A (Sym "cond") :: branches) -> (* Cond: (cond (p1 e1) (p2 e2) ...) *)
      infer_cond_type env branches
  
  (* Arithmetic :: +, * (at least 2 args, all Int) -> Int *)
  | L (A (Sym "+") :: args) when List.length args >= 2 ->
      infer_vararg_int_op env args "+"
  | L (A (Sym "*") :: args) when List.length args >= 2 ->
      infer_vararg_int_op env args "*"
  | L (A (Sym "+") :: _) -> TypeError "+: requires at least 2 arguments"
  | L (A (Sym "*") :: _) -> TypeError "*: requires at least 2 arguments"
  
  (* Binary arithmetic :: -, div, mod (exactly 2 Int args) -> Int *)
  | L [A (Sym "-"); a; b] -> infer_binary_int_op env a b "-"
  | L [A (Sym "div"); a; b] -> infer_binary_int_op env a b "div"
  | L [A (Sym "mod"); a; b] -> infer_binary_int_op env a b "mod"
  | L (A (Sym "-") :: _) -> TypeError "-: requires exactly 2 arguments"
  | L (A (Sym "div") :: _) -> TypeError "div: requires exactly 2 arguments"
  | L (A (Sym "mod") :: _) -> TypeError "mod: requires exactly 2 arguments"
  
  (* Comparison :: >, <, >=, <= (2 Int args) -> Bool *)
  | L [A (Sym ">"); a; b] -> infer_comparison_op env a b ">"
  | L [A (Sym "<"); a; b] -> infer_comparison_op env a b "<"
  | L [A (Sym ">="); a; b] -> infer_comparison_op env a b ">="
  | L [A (Sym "<="); a; b] -> infer_comparison_op env a b "<="
  | L [A (Sym "="); a; b] -> infer_comparison_op env a b "="
  | L [A (Sym "=/="); a; b] -> infer_comparison_op env a b "=/="
  | L (A (Sym ">") :: _) -> TypeError ">: requires exactly 2 arguments"
  | L (A (Sym "<") :: _) -> TypeError "<: requires exactly 2 arguments"
  | L (A (Sym ">=") :: _) -> TypeError ">=: requires exactly 2 arguments"
  | L (A (Sym "<=") :: _) -> TypeError "<=: requires exactly 2 arguments"
  
  (* Boolean not :: (not x) -> Bool *)
  | L [A (Sym "not"); arg] ->
      (match infer_type env arg with
       | TypeOk types ->
            if List.exists (type_equal TBool) types then TypeOk [TBool]
            else TypeError "not: argument must be Bool"
       | TypeError msg -> TypeError msg)
  | L (A (Sym "not") :: _) -> TypeError "not: requires exactly 1 argument"
  
  (* Boolean and, or :: (and x y), (or x y) -> Bool *)
  | L [A (Sym "and"); a; b] -> infer_bool_binary_op env a b "and"
  | L [A (Sym "or"); a; b] -> infer_bool_binary_op env a b "or"
  | L (A (Sym "and") :: _) -> TypeError "and: requires exactly 2 arguments"
  | L (A (Sym "or") :: _) -> TypeError "or: requires exactly 2 arguments"
  
  | L [A (Sym "lambda"); L params; body] -> (* Lambda: (lambda (p1 ... pn) body) *)
      infer_lambda_type env params body
  | L [A (Sym "label"); A (Ident f); lambda_expr] -> (* Label: (label f (lambda ...)) *)
      infer_label_type env f lambda_expr
  | L [A (Sym "defun"); A (Ident f); L params; body] -> (* Defun: (defun f (p1 ... pn) body) *)
      infer_defun_type env f params body
  | L (func :: args) -> (* Function application: (f e1 ... en) *)
      infer_application_type env func args

and infer_quoted_type expr = (* infer type of quoted expression *)
  match expr with
  | A (Num _) -> TypeOk [TInt]
  | A _ -> TypeOk [TAtom; TAny] (* Quoted atoms *)
  | L [] -> TypeOk [TBool; TList 0]
  | L elems -> TypeOk [TList (List.length elems)]

and is_cxr_op s = (* check if string is a cxr operation (car, cdr, cadr, etc.) *)
  String.length s >= 3 &&
  s.[0] = 'c' &&
  s.[String.length s - 1] = 'r' &&
  let middle = String.sub s 1 (String.length s - 2) in
  String.for_all (fun c -> c = 'a' || c = 'd') middle

and infer_cxr_type env op arg = (* infer type for cxr operations (car, cdr, cadr, etc.) *)
  let middle = String.sub op 1 (String.length op - 2) in
  let num_ops = String.length middle in
  match infer_type env arg with
  | TypeOk types ->
      (* Each 'a' or 'd' requires at least List(1) *)
      let valid_results = List.filter_map (fun t ->
        match t with
        | TList n when n >= num_ops -> 
            (* After applying ops, result depends on what we extract or not *)
            Some TAny (* Could be any type depending on list contents *)
        | _ -> None
      ) types in
      if valid_results = [] then
        TypeError (Printf.sprintf "%s: argument must be List(n) with n >= %d" op num_ops)
      else TypeOk (unique_types valid_results)
  | TypeError msg -> TypeError msg

and infer_cond_type env branches = (* infer type for cond expression *)
  if branches = [] then TypeError "cond: requires at least one branch"
  else
    let check_branch branch =
      match branch with
      | L [pred; result] ->
          (match infer_type env pred with
           | TypeOk types ->
               if List.exists (type_equal TBool) types then
                 infer_type env result
               else TypeError "cond: predicate must be Bool"
           | TypeError msg -> TypeError msg)
      | _ -> TypeError "cond: each branch must be a list of 2 elements"
    in
    let branch_results = List.map check_branch branches in
    (* Collect all possible return types (weak typing - allow different types) *)
    flatten_types branch_results |> function
    | TypeOk types -> TypeOk (unique_types types)
    | err -> err

and infer_vararg_int_op env args op_name = (* infer type for variadic Int operators: + and * *)
  let arg_types = List.map (infer_type env) args in
  let all_int = List.for_all (function
    | TypeOk types -> List.exists (type_equal TInt) types
    | TypeError _ -> false
  ) arg_types in
  if all_int then TypeOk [TInt]
  else TypeError (Printf.sprintf "%s: all arguments must be Int" op_name)

and infer_binary_int_op env a b op_name = (* infer type for binary Int operators (-, div, mod) *)
  match infer_type env a, infer_type env b with
  | TypeOk t1, TypeOk t2 ->
      if List.exists (type_equal TInt) t1 && List.exists (type_equal TInt) t2 then
        TypeOk [TInt]
      else TypeError (Printf.sprintf "%s: both arguments must be Int" op_name)
  | TypeError msg, _ -> TypeError msg
  | _, TypeError msg -> TypeError msg

and infer_comparison_op env a b op_name = (* infer type for comparison operators (>, <, >=, <=, =, =/=) *)
  match infer_type env a, infer_type env b with
  | TypeOk t1, TypeOk t2 ->
      if List.exists (type_equal TInt) t1 && List.exists (type_equal TInt) t2 then
        TypeOk [TBool]
      else TypeError (Printf.sprintf "%s: both arguments must be Int" op_name)
  | TypeError msg, _ -> TypeError msg
  | _, TypeError msg -> TypeError msg

and infer_bool_binary_op env a b op_name = (* infer type for boolean binary operators (and, or) *)
  match infer_type env a, infer_type env b with
  | TypeOk t1, TypeOk t2 ->
      if List.exists (type_equal TBool) t1 && List.exists (type_equal TBool) t2 then
        TypeOk [TBool]
      else TypeError (Printf.sprintf "%s: both arguments must be Bool" op_name)
  | TypeError msg, _ -> TypeError msg
  | _, TypeError msg -> TypeError msg

and infer_lambda_type env params body = (* infer type for lambda expression *)
  (* Extract parameter names *)
  let param_names = List.filter_map (function
    | A (Ident name) -> Some name
    | A (Sym name) -> Some name
    | _ -> None
  ) params in
  if List.length param_names <> List.length params then
    TypeError "lambda: all parameters must be identifiers"
  else
    (* Bind parameters with TAny type in new environment *)
    let param_bindings = List.map (fun name -> (name, TAny)) param_names in
    let new_env = extend_env env param_bindings in
    match infer_type new_env body with
    | TypeOk ret_types ->
        let func_types = List.map (fun ret ->
          TFun (List.map (fun _ -> TAny) param_names, ret)
        ) ret_types in
        TypeOk (unique_types func_types)
    | TypeError msg -> TypeError msg

and infer_label_type env f lambda_expr = (* infer type for label (recursive function binding) *)
  let placeholder_env = extend_env env [(f, TFun ([], TAny))] in (*placeholder type*)
  match infer_type placeholder_env lambda_expr with
  | TypeOk types -> TypeOk types
  | TypeError msg -> TypeError msg

and infer_defun_type env f params body = (* infer type for defun (like let rec) *)
  let param_names = List.filter_map (function
    | A (Ident name) -> Some name
    | A (Sym name) -> Some name
    | _ -> None
  ) params in
  if List.length param_names <> List.length params then
    TypeError "defun: all parameters must be identifiers"
  else
    (* Create recursive binding *)
    let param_bindings = List.map (fun name -> (name, TAny)) param_names in
    let rec_env = extend_env env [(f, TFun (List.map (fun _ -> TAny) param_names, TAny))] in
    let body_env = extend_env rec_env param_bindings in
    match infer_type body_env body with
    | TypeOk ret_types ->
        let func_types = List.map (fun ret ->
          TFun (List.map (fun _ -> TAny) param_names, ret)
        ) ret_types in
        TypeOk (unique_types func_types)
    | TypeError msg -> TypeError msg

and infer_application_type env func args = (* infer type for function application *)
  match infer_type env func with
  | TypeOk func_types ->
      let applicable_returns = List.filter_map (function
        | TFun (param_types, ret_type) when List.length param_types = List.length args ->
            (* Check if argument types match parameter types *)
            let arg_type_results = List.map (infer_type env) args in
            let all_ok = List.for_all (function TypeOk _ -> true | _ -> false) arg_type_results in
            if all_ok then Some ret_type else None
        | TAny -> Some TAny (* Applying unknown function *)
        | _ -> None
      ) func_types in
      if applicable_returns = [] then
        (* Could be a built-in or unknown function, return TAny *)
        TypeOk [TAny]
      else TypeOk (unique_types applicable_returns)
  | TypeError msg -> TypeError msg

let typecheck_program (exprs : exp list) : (exp * type_result) list = (* type check a complete program *)
  let rec loop env acc = function
    | [] -> List.rev acc
    | expr :: rest ->
        let result = infer_type env expr in
        let next_env =
          match expr, result with
          | L [A (Sym "defun"); A (Ident f); _; _], TypeOk (t :: _) -> extend_env env [(f, t)]
          | L [A (Sym "label"); A (Ident f); _], TypeOk (t :: _) -> extend_env env [(f, t)]
          | _ -> env
        in
        loop next_env ((expr, result) :: acc) rest
  in
  loop [] [] exprs

let print_type_result (expr : exp) (result : type_result) = (* pretty print type check results *)
  let rec exp_to_string = function
    | A (Num _) -> "<num>"
    | A (Ident s) -> s
    | A (Sym s) -> s
    | L [] -> "()"
    | L (e :: _) -> Printf.sprintf "(%s ...)" (exp_to_string e)
  in
  match result with
  | TypeOk types ->
      Printf.printf "%s : %s\n" (exp_to_string expr) (types_to_string types)
  | TypeError msg ->
      Printf.printf "%s : TYPE ERROR - %s\n" (exp_to_string expr) msg

let typecheck_and_print (exprs : exp list) = (* main entry point for type checking *)
  let results = typecheck_program exprs in
  List.iter (fun (e, r) -> print_type_result e r) results


(*--------------------- Testing ---------------------*)

(* Uncomment the following to test *)
(* 
let () =
  (* Test expressions *)
  let test_exprs = [
    (* Integer constant *)
    A (Num (BIGNUM.BIGNUM.make BIGNUM.BIGNUM.NonNeg [4; 2]));
    
    (* Boolean t *)
    A (Sym "t");
    
    (* Empty list - should have Bool and List(0) *)
    L [];
    
    (* Quoted list *)
    L [A (Sym "quote"); L [A (Sym "a"); A (Sym "b"); A (Sym "c")]];
    
    (* Arithmetic *)
    L [A (Sym "+"); A (Num (BIGNUM.BIGNUM.make BIGNUM.BIGNUM.NonNeg [1])); 
                    A (Num (BIGNUM.BIGNUM.make BIGNUM.BIGNUM.NonNeg [2]))];
    
    (* Comparison *)
    L [A (Sym ">"); A (Num (BIGNUM.BIGNUM.make BIGNUM.BIGNUM.NonNeg [5]));
                   A (Num (BIGNUM.BIGNUM.make BIGNUM.BIGNUM.NonNeg [3]))];
    
    (* Lambda *)
    L [A (Sym "lambda"); L [A (Ident "x")]; 
       L [A (Sym "+"); A (Ident "x"); A (Num (BIGNUM.BIGNUM.make BIGNUM.BIGNUM.NonNeg [1]))]];
  ] in
  
  Printf.printf "=== LITHP Type Checker Results ===\n\n";
  typecheck_and_print test_exprs 
  *)
