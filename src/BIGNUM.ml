module BIGNUM : sig
 type sign = Neg | NonNeg
 type bigint
 type myBool = T | F
 type comparator = Gr | Eq | Ls
     (*functions*)
 val make : sign -> int list -> bigint
 val absolute_value : bigint -> bigint
 val unary_negation : bigint -> bigint
 val equal : bigint -> bigint -> myBool
 val greater_than : bigint -> bigint -> myBool
 val less_than : bigint -> bigint -> myBool
 val great_or_equal : bigint -> bigint -> myBool
 val less_or_equal : bigint -> bigint -> myBool
 val addition : bigint -> bigint -> bigint
 val subtraction : bigint -> bigint -> bigint
 val multiplication : bigint -> bigint -> bigint
 val quotient : bigint -> bigint -> bigint
 val remainder : bigint -> bigint -> bigint
 val int_to_bigint : int -> bigint
 val pretty_print : bigint -> unit
 
end = struct
                   (** Represents an arbitrary precision integer.

   REPRESENTATION =>
           Each bigint 'b' is represented as (s,l) where,
               * s -> sign of b: Neg or NonNeg
               * l -> list of decimal digits of b
   REPRESENTATIONAL INVARIANT =>
   For any bigint (s,digits):
   1. Valid Range: Every Element 'd' in 'digits' list must be 0 to 9 inclusive
   2. Order: The list is reprsented as MSD (Most Significant Digit) first.
               Eg : -123 is represented as (Neg, [1; 2; 3])
   3. No Leading Zeroes: The List does not contain leading zeroes
                 Eg: 00123 is represented as (NonNeg, [1; 2; 3]
         (The number 0 is represented as (NonNeg, [0]))

 *)
 exception DivisionByZero
 type bigint = sign*int list
 and sign = Neg | NonNeg
 type myBool = T | F
 let my_or x y=
   match x,y with
   | F, F -> F
   | _ -> T
 let my_and x y =
   match x,y with
   | T, T -> T
   | _ -> F
 let my_not = function
   | F->T
   | T->F
 type comparator =
   | Gr
   | Eq
   | Ls

 let normalizer b =
   match b with
   | Neg, [0] -> NonNeg, [0]
   | _ -> b
 let rec strip_zeroes l =
   match l with
   | 0 :: [] -> [0] (*represtation of Zero*)
   | 0 :: t  -> strip_zeroes t
   | _ ->l
 let value_bi (bi : bigint) =
   if snd bi = [] then failwith "Empty List - BigInt Number Error!, Do you mean (NonNeg, [0])?"
   else strip_zeroes (snd bi)
 let sign_bi (bi : bigint) =
   if snd bi = [0] then NonNeg
   else fst bi

 let make s l =
   let cleaned = strip_zeroes l in
   if  cleaned = [] then failwith "Empty List - BigInt Number Error!, Do you mean (NonNeg, [0])?"
   else if cleaned = [0] then (NonNeg, [0])
   else (s, cleaned)

 let absolute_value (bi : bigint) =
   match bi with
   | (_,l) ->(NonNeg,l)
 let unary_negation (bi : bigint) =
   match bi with
   | (_,[0]) -> (NonNeg, [0])
   | (Neg, l)->(NonNeg, l)
   | (NonNeg, l)->(Neg,l)

 let rec compare_equal_lists l1 l2 =
   match l1, l2 with
   | [], [] -> Eq
   | x::xs, y::ys ->
       if x > y then Gr
       else if x < y then Ls
       else compare_equal_lists xs ys
   | _ -> Eq (*not reachable*)
 let rec compare_lists l1 l2 =
   let l1s = strip_zeroes l1 in
   let l2s = strip_zeroes l2 in
   let n1 = List.length l1s in
   let n2 = List.length l2s in
   if n1>n2 then Gr
   else if n1<n2 then Ls
   else compare_equal_lists l1s l2s

 let equal b1 b2 =
   if (value_bi b1) = [0] && (value_bi b2) = [0] then T
   else if ((sign_bi b1 = sign_bi b2) && (compare_lists (value_bi b1) (value_bi b2) = Eq)) then T
   else F
 let greater_than b1 b2 =
   if (value_bi b1) = [0] && (value_bi b2) = [0] then F
   else
   if (sign_bi b1 = NonNeg) then
     if (sign_bi b2 = Neg) then T
     else (*sign_bi b2 = NonNeg*)
     if (compare_lists (value_bi b1) (value_bi b2)) = Gr then T
     else F
   else (*sign_bi b1 = Neg*)
   if (sign_bi b2 = NonNeg) then F
   else (*sign_ni b2 = Neg*)
   if (compare_lists (value_bi b1) (value_bi b2)) = Ls then T
   else F
 let less_than b1 b2 =
   if (value_bi b1) = [0] && (value_bi b2) = [0] then F
   else
   if (sign_bi b1 = NonNeg) then
     if (sign_bi b2 = Neg) then F
     else (*sign_bi l2 = NonNeg*)
     if (compare_lists (value_bi b1) (value_bi b2)) = Ls then T
     else F
   else (*sign_bi b1 = Neg*)
   if (sign_bi b2 = NonNeg) then T
   else (*sign_ni b2 = Neg*)
   if (compare_lists (value_bi b1) (value_bi b2)) = Gr then T
   else F
 let great_or_equal l1 l2 =
   my_or (greater_than l1 l2) (equal l1 l2)
 let less_or_equal l1 l2 =
   my_or (less_than l1 l2) (equal l1 l2)

 let adder l1 l2 =
   let l1r = List.rev l1 in
   let l2r = List.rev l2 in
   let rec aux l1 l2 carry acc =
     match l1, l2 with
     | [], [] -> if carry = 0 then acc else carry ::acc (* works for [0] + [0] = [0]*)
     | x :: xs, [] ->
         let s = x + carry in
         aux xs [] (s/10) ((s mod 10)::acc)
     | [], y::ys ->
         let s = y + carry in
         aux [] ys (s/10) ((s mod 10)::acc)
     | x::xs, y::ys ->
         let s = x + y + carry in
         aux xs ys (s/10) ((s mod 10)::acc)
   in
   aux l1r l2r 0 []
 let minuser l1 l2 =
   let l1r = List.rev l1 in
   let l2r = List.rev l2 in
   let rec aux l1 l2 borrow acc = (*l1 > l2*)
     match l1,l2 with
     | [], [] -> acc
     | x :: xs, [] ->
         let m = x - borrow in
         if m < 0 then aux xs [] 1 ((10+m)::acc)
         else aux xs [] 0 (m::acc)
     | x :: xs, y::ys ->
         let m = x - y - borrow in
         if m < 0 then aux xs ys 1 ((10+m)::acc)
         else aux xs ys 0 (m::acc)
     | [], y::ys ->
         failwith "Error! (negative number in minus)"
   in
   strip_zeroes ((aux l1r l2r 0 [])) (**)

 let addition b1 b2 =
   let s1 = sign_bi b1 in
   let s2 = sign_bi b2 in
   let v1 = value_bi b1 in
   let v2 = value_bi b2 in
   match s1,s2 with
   | NonNeg, NonNeg -> NonNeg, adder v1 v2
   | Neg, Neg -> Neg, adder v1 v2
   | NonNeg, Neg ->
       if (less_than (absolute_value b1) (absolute_value b2) = T) then Neg, minuser v2 v1
       else NonNeg, minuser v1 v2
   | Neg, NonNeg ->
       if (greater_than (absolute_value b1) (absolute_value b2) = T) then Neg, minuser v1 v2
       else NonNeg, minuser v2 v1
 let subtraction b1 b2 = (*b1-b2*)
   let s1 = sign_bi b1 in
   let s2 = sign_bi b2 in
   let v1 = value_bi b1 in
   let v2 = value_bi b2 in
   match s1, s2 with
   | NonNeg, NonNeg ->
       if (less_than (absolute_value b1) (absolute_value b2) = T) then Neg, minuser v2 v1
       else NonNeg, minuser v1 v2
   | Neg, Neg ->
       if (greater_than (absolute_value b1) (absolute_value b2) = T) then Neg, minuser v1 v2
       else NonNeg, minuser v2 v1
   | NonNeg, Neg -> NonNeg, adder v1 v2
   | Neg, NonNeg -> Neg, adder v1 v2

 let digit_multiplication l d =
   if d = 0 then [0]
   else
     let lr = List.rev l in
     let rec aux l carry acc =
       match l with
       | [] ->
           if carry = 0 then acc
           else carry :: acc
       | x :: xs ->
           let prod = x * d + carry in
           aux xs (prod / 10) ((prod mod 10) :: acc)
     in
     aux lr 0 []
 let ten_power_multiplication l n =
   let lr = List.rev l in
   let rec aux l n =
     if n = 0 then l
     else aux (0::l) (n-1)
   in
   List.rev (aux lr n)
 let multiplier l1 l2 =
   let l2r = List.rev l2 in
   let rec aux l2 shift acc =
     match l2 with
     | [] -> acc
     | d :: ds ->
         let partial = digit_multiplication l1 d in
         let shifted = ten_power_multiplication partial shift in
         let new_acc = adder acc shifted in
         aux ds (shift + 1) new_acc
   in
   aux l2r 0 [0]
 let multiplication b1 b2 =
   let s1 = sign_bi b1 in
   let s2 = sign_bi b2 in
   let v1 = value_bi b1 in
   let v2 = value_bi b2 in
   let m = multiplier v1 v2 in
   if m = [0] then (NonNeg, [0])
   else
     match s1, s2 with
     | x, y when x = y -> NonNeg, m
     | _ -> Neg, m

 let quotienter l1 l2 = (*l1/l2 => l1 = l2*q + r*)
   let rec aux digits rem acc = (*acc = q*)
     match digits with
     | [] -> acc
     | d :: ds ->
         let rem = adder [d] (ten_power_multiplication rem 1) in
         let rec try_next_digit counter current =
           if compare_lists rem current = Eq then counter
           else if compare_lists rem current = Ls then counter-1
           else try_next_digit (counter+1) (adder current l2)
         in
         let q_digit =
           if compare_lists rem l2 = Ls then 0
           else try_next_digit 1 l2
         in
         let new_rem = minuser rem (digit_multiplication l2 q_digit) in
         aux ds new_rem (q_digit :: acc)
   in
   if l2 = [0] then raise DivisionByZero
   else List.rev (aux l1 [0] [])
 let quotient b1 b2 =
   let s1 = sign_bi b1 in
   let s2 = sign_bi b2 in
   let v1 = value_bi b1 in
   let v2 = value_bi b2 in
   let q = strip_zeroes (quotienter v1 v2) in
   if q = [0] then (NonNeg, [0])
   else
     match s1,s2 with
     | x,y when x = y -> NonNeg, q
     | _ -> Neg, q
 let remainder b1 b2 =
   subtraction b1 (multiplication b2 (quotient b1 b2))

 let int_to_bigint x =
   if x = 0 then (NonNeg, [0])
   else
     let rec aux x acc =
       match x with
       | 0 -> acc
       | n -> (aux (n/10) (abs(n mod 10) :: acc))
     in
     if x > 0 then (NonNeg, aux x [])
     else Neg, aux (abs x) []

 let rec print_lst = function
   | [] -> ()
   | h :: t ->
       Printf.printf "%d" h;
       print_lst t
 let pretty_print b =
   let s = sign_bi b in
   let v = value_bi b in
   if s = Neg then Printf.printf "-";
   print_lst v;
end

          (*Testing*)

(*The following snippet takes input n from user and print 2^n using BIGNUM library*)
   (*Normal int in ocaml can't even print 2^64 due to size limit of int type*)
   (*Using BIGNUM we're able to print 2^10000 easily within a second*)

   (*--- Uncomment the following snippet--------*)

(* let test_tail_power_two x = 
  let pow2 b = 
    let rec aux n acc =
      if n = 0 then acc
      else
        aux (n-1) (BIGNUM.multiplication acc (BIGNUM.make NonNeg [2]))
    in
    aux b (BIGNUM.make NonNeg [1])
  in
  let b = pow2 x in
  Printf.printf "tail 2^%d = " x;
  BIGNUM.pretty_print b;
  print_newline ()

let () = 
while true do 
  Printf.printf "What power of 2 do you want to print?";
  print_newline ();
  flush stdout;
  let s = input_line stdin in
  let x = int_of_string s in
  test_tail_power_two x
done *)