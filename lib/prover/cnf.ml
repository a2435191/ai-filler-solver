type 'v literal = Pos of 'v | Neg of 'v

type 'v clause = 'v literal list
(** or'ed *)

type 'v t = 'v clause list
(** and'ed *)

type 'v cnf = 'v t

(* Compute the extension of CNF formulas to fields, so that the extension agrees with the
   original formula on all boolean inputs (identifying [true] with [1] and [false] with [0]).
   The field is passed as a first-class module, e.g. [poly_eval (module F) f x]. *)

(** Evaluate [f_l (x)], where [x] is a vector (i.e. mapping from variable
    symbols to field elements) *)
let poly_eval_literal (type a) (module F : Prime.Field with type t = a) l
    (x : 'v -> a) : a =
  match l with Pos v -> x v | Neg v -> F.sub F.one (x v)

(** Evaluate [f_c (x)] as [1 - product_(i) of (1 - x_i)]. (We can't just sum
    because e.g. clauses with two [true] elements would evaluate to [2], not
    [1]) *)
let poly_eval_clause (type a) (module F : Prime.Field with type t = a)
    (c : 'v clause) (x : 'v -> a) : a =
  let negations =
    List.map (fun l -> F.sub F.one (poly_eval_literal (module F) l x)) c
  in
  F.sub F.one (List.fold_left F.mul F.one negations)

let poly_eval (type a) (module F : Prime.Field with type t = a) (f : 'v cnf)
    (x : 'v -> a) : a =
  List.fold_left
    (fun acc c -> F.mul acc (poly_eval_clause (module F) c x))
    F.one f
