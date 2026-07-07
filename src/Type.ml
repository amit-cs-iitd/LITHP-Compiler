(** Type definitions for LITHP type system
    
    REPRESENTATION =>
        Types in LITHP are:
        - TInt    : Type of bigint constants
        - TBool   : Type of boolean values (t and ())
        - TList n : Type of lists with n elements
        - TFun    : Function type from argument types to return type
        - TAny    : Polymorphic type (used for quoted atoms)
        - TAtom   : Type of atomic symbols (identifiers)
    
    DESIGN DECISION =>
        - () has both TBool and TList 0 types (context decides)
        - t has type TBool
        - Quoted expressions preserve their underlying type
        - Functions are typed as (arg_types) -> return_type
*)

type lithp_type =
  | TInt
  | TBool
  | TList of int
  | TFun of lithp_type list * lithp_type
  | TAny
  | TAtom

type type_env = (string * lithp_type) list (* maps identifiers to their types *)

type type_result = (* can have multiple possible types *)
  | TypeOk of lithp_type list
  | TypeError of string
let rec type_to_string = function
  | TInt -> "Int"
  | TBool -> "Bool"
  | TList n -> Printf.sprintf "List(%d)" n
  | TFun (args, ret) ->
      let args_str = String.concat " * " (List.map type_to_string args) in
      Printf.sprintf "(%s) -> %s" args_str (type_to_string ret)
  | TAny -> "Any"
  | TAtom -> "Atom"

let types_to_string types =
  String.concat " | " (List.map type_to_string types)

let rec type_equal t1 t2 =
  match t1, t2 with
  | TInt, TInt -> true
  | TBool, TBool -> true
  | TList n1, TList n2 -> n1 = n2
  | TFun (args1, ret1), TFun (args2, ret2) ->
      List.length args1 = List.length args2 &&
      List.for_all2 type_equal args1 args2 &&
      type_equal ret1 ret2
  | TAny, _ -> true
  | _, TAny -> true
  | TAtom, TAtom -> true
  | _ -> false
let can_unify t1 t2 =
  match t1, t2 with
  | TAny, _ -> true
  | _, TAny -> true
  | _ -> type_equal t1 t2
