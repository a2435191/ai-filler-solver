(* Univariate polynomials over a prime field, represented as a list of
   coefficients. Functions take the field as a first-class module, e.g.
   [Poly.eval (module F) f x] after [let module F = (val Prime.field p)]. *)

type 'a t = 'a list
(** Polynomial coefficients. Starts with the x^0 (constant) coefficient if not
    empty. *)

(** Evaluate [f] at [x]. See [Cnf.poly_eval] for a version that does this for
    the polynomial extension from a CNF, without actually computing the
    coefficients of the CNF. *)
let eval (type a) (module F : Prime.Field with type t = a) (f : a t) (x : a) : a
    =
  let rec go acc = function
    | [] -> acc
    | c0 :: rest -> go F.(add c0 (mul x acc)) rest
  in
  go F.zero (List.rev f)
