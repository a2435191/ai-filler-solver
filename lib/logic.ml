(* Boolean circuits and formulas *)

(** ['a formula] is the type of Boolean formulas with literals of type ['a] *)
type 'a formula =
  | Literal of 'a
  | Not of 'a formula
  | And of ('a formula * 'a formula)
  | Or of ('a formula * 'a formula)

let rec eval_formula (f : 'a -> bool) : 'a formula -> bool = function
  | Literal x -> f x
  | Not p -> not (eval_formula f p)
  | And (l, r) -> eval_formula f l && eval_formula f r
  | Or (l, r) -> eval_formula f l || eval_formula f r

let notf phi = Not phi
let andf phi1 phi2 = And (phi1, phi2)
let orf phi1 phi2 = Or (phi1, phi2)

type 'a cnf3_literal = Pos of 'a | Neg of 'a
type 'a cnf3_clause = 'a cnf3_literal list

type 'a cnf3 = 'a cnf3_clause list
(** ['a cnf3] is the type of 3-CNFs with literals of type ['a] *)

let eval_cnf_literal (f : 'a -> bool) : 'a cnf3_literal -> bool = function
  | Pos x -> f x
  | Neg x -> not (f x)

let rec eval_cnf_clause (f : 'a -> bool) : 'a cnf3_clause -> bool = function
  | [] -> false
  | hd :: tl -> eval_cnf_literal f hd || eval_cnf_clause f tl

let rec eval_cnf (f : 'a -> bool) : 'a cnf3 -> bool = function
  | [] -> true
  | hd :: tl -> eval_cnf_clause f hd && eval_cnf f tl

let formula_of_literal : 'a cnf3_literal -> 'a formula = function
  | Pos x -> Literal x
  | Neg x -> Not (Literal x)

let formula_of_clause (clause : 'a cnf3_clause) =
  match List.map formula_of_literal clause with
  | [] -> failwith "empty CNF clause"
  | hd :: tl -> List.fold_left orf hd tl

let formula_of_cnf (cnf : 'a cnf3) =
  match List.map formula_of_clause cnf with
  | [] -> failwith "empty CNF"
  | hd :: tl -> List.fold_left andf hd tl

let product_map f l1 l2 = List.concat_map (fun x -> List.map (f x) l2) l1

let rec cnf_of_formula : 'a formula -> 'a cnf3 = function
  | Literal x -> [ [ Pos x ] ]
  | Not (Literal x) -> [ [ Neg x ] ]
  | Not (Not f) -> cnf_of_formula f
  | Not (Or (l, r)) -> cnf_of_formula (And (Not l, Not r))
  | Not (And (l, r)) -> cnf_of_formula (Or (Not l, Not r))
  | And (l, r) -> cnf_of_formula l @ cnf_of_formula r
  | Or (l, r) ->
      let l_cnf = cnf_of_formula l and r_cnf = cnf_of_formula r in
      product_map ( @ ) l_cnf r_cnf
