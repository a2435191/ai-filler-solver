(* Univariate polynomials, represented as a list of coefficients *)

type t = int list
(** Polynomial coefficients. Starts with the x^0 (constant) coefficient if not
    empty. *)

(* TODO: do this in a field and with really big numbers *)
let rec eval (f : t) x =
  let rec go acc = function
    | [] -> acc
    | c0 :: rest -> go (c0 + (x * acc)) rest
  in
  go 0 (List.rev f)
