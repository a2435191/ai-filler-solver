(* Univariate polynomials, represented as a list of coefficients *)

type t = int list
(** Polynomial coefficients. Starts with the x^0 (constant) coefficient if not
    empty. *)

(* TODO: do this in a field and with really big numbers. make TR *)
let rec eval (f : t) x =
  match f with [] -> 0 | c0 :: rest -> c0 + (x * eval rest x)
