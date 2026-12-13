(* Boolean circuit *)
type index = int

type node =
  | Var of Var.t
  | And of (index * index)
  | Or of (index * index)
  | Not of index

let cvar v = Var v
let cand l r = And (l, r)
let cor l r = Or (l, r)
let cnot x = Not x

(* Each index is for something later in the array  *)
type t = node array

let rec check (c : t) (i : index) =
  if i < 0 || i >= Array.length c then
    invalid_arg (Printf.sprintf "Index %d is out of range" i);
  match c.(i) with
  | Var _ -> ()
  | And (l, r) | Or (l, r) ->
      if l <= i || r <= i then
        invalid_arg
          (Printf.sprintf
             "The %s subformula at index %d references index %d (not later)"
             (if l <= i then "left" else "right")
             i l);
      check c l;
      check c r
  | Not x ->
      if x <= i then
        invalid_arg
          (Printf.sprintf
             "The subformula at index %d references index %d (not later)" i x);
      check c x

let rec eval (f : Var.t -> bool) (c : t) (i : index) =
  match c.(i) with
  | Var v -> f v
  | And (l, r) -> eval f c l && eval f c r
  | Or (l, r) -> eval f c l || eval f c r
  | Not x -> not (eval f c x)

(** Indices of subformulas (not including simple variables or [i] itself) *)
let subformulas (c : t) (i : index) =
  let rec go ?(include_self = true) i =
    assert (0 <= i && i < Array.length c);
    let head = if include_self then [ i ] else [] in
    match c.(i) with
    | Var _ -> []
    | And (l, r) | Or (l, r) -> List.sort_uniq Int.compare (head @ go l @ go r)
    | Not x -> List.sort_uniq Int.compare (head @ go x)
  in
  go ~include_self:false i

type cnf_literal = Pos of Var.t | Neg of Var.t

type cnf_clause = cnf_literal list
(** or'ed *)

type cnf = cnf_clause list
(** and'ed *)

module IndexSet = Hashtbl.Make (Int)

(** c <-> ~a expressed in CNF *)
let tseytin_subexp_not c a : cnf = [ [ Neg c; Neg a ]; [ Pos c; Pos a ] ]

(** c <-> (a /\ b) expressed in CNF *)
let tseytin_subexp_and c a b : cnf =
  [ [ Neg a; Neg b; Pos c ]; [ Pos a; Neg c ]; [ Pos b; Neg c ] ]

(** c <-> (a \/ b) expressed in CNF *)
let tseytin_subexp_or c a b : cnf =
  [ [ Pos a; Pos b; Neg c ]; [ Neg a; Pos c ]; [ Neg b; Pos c ] ]

(** https://en.wikipedia.org/wiki/Tseytin_transformation *)
let tseytin (c : t) (i : index) : cnf =
  let new_vars = IndexSet.create 256 in
  let get_var_for_expr i =
    match c.(i) with
    | Var v -> v
    | _ -> (
        match IndexSet.find_opt new_vars i with
        | Some v -> v
        | None ->
            let v = Var.fresh () in
            IndexSet.add new_vars i v;
            v)
  in
  let rec go i =
    if IndexSet.mem new_vars i then []
    else
      let this_var = get_var_for_expr i in
      match c.(i) with
      | Var _ -> []
      | Not x ->
          (* HACK *)
          let x_res = go x in
          let x_var = get_var_for_expr x in
          tseytin_subexp_not this_var x_var @ x_res
      | And (l, r) ->
          let l_res = go l in
          let r_res = go r in
          let l_var = get_var_for_expr l in
          let r_var = get_var_for_expr r in
          tseytin_subexp_and this_var l_var r_var @ l_res @ r_res
      | Or (l, r) ->
          let l_res = go l in
          let r_res = go r in
          let l_var = get_var_for_expr l in
          let r_var = get_var_for_expr r in
          tseytin_subexp_or this_var l_var r_var @ l_res @ r_res
  in
  let constraint_subexps = go i in
  let head_var = get_var_for_expr i in
  [ Pos head_var ] :: constraint_subexps

(** ((p \/ q) /\ r) -> (~s) *)
let ex1 : t =
  let p = Var.fresh ()
  and q = Var.fresh ()
  and r = Var.fresh ()
  and s = Var.fresh () in
  [|
    Or (1, 7); Not 2; And (3, 6); Or (4, 5); Var p; Var q; Var r; Not 8; Var s;
  |]

(** (~x1 /\ x2) \/ (x1 /\ ~x2) \/ (~x2 /\ x3) *)
let ex2 : t =
  let x1 = Var.fresh () and x2 = Var.fresh () and x3 = Var.fresh () in
  [|
    Or (1, 10);
    Or (2, 6);
    And (3, 5);
    Not 4;
    Var x1;
    Var x2;
    And (7, 8);
    Var x1;
    Not 9;
    Var x2;
    And (11, 13);
    Not 12;
    Var x2;
    Var x3;
  |]

let rec for_any = function
  | [] -> false
  | true :: _ -> true
  | false :: tl -> for_any tl

let eval_cnf (f : Var.t -> bool) (c : cnf) =
  List.for_all
    (fun cl ->
      List.map (function Pos v -> f v | Neg v -> not (f v)) cl |> for_any)
    c
