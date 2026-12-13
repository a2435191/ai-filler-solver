type 'v literal = Pos of 'v | Neg of 'v

type 'v clause = 'v literal list
(** or'ed *)

type 'v t = 'v clause list
(** and'ed *)

type 'v cnf = 'v t

(* TODO: do this in a field and with really big numbers. *)

(* Compute the extension of CNF formulas to fields, so that the extension agrees with the 
   original formula on all boolean inputs (identifying [true] with [1] and [false] with [0]) *)

(** Evaluate [f_l (x)], where [x] is a vector (i.e. mapping from variable
    symbols to field elements) *)
let poly_eval_literal l x = match l with Pos v -> x v | Neg v -> 1 - x v

(** Evaluate [f_c (x)] as [1 - product_(i) of (1 - x_i)]. (We can't just sum
    because e.g. clauses with two [true] elements would evaluate to [2], not
    [1]) *)
let poly_eval_clause (c : 'v clause) x =
  let negations = List.map (fun l -> 1 - poly_eval_literal l x) c in
  1 - List.fold_left ( * ) 1 negations

let poly_eval (f : 'v cnf) x =
  List.(fold_left ( * ) 1 (map (fun c -> poly_eval_clause c x) f))
