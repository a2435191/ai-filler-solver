open Cnf
open Var

(* Boolean circuit *)
type index = int

type 'v node =
  | Var of 'v
  | And of (index * index)
  | Or of (index * index)
  | Not of index

let cvar v = Var v
let cand l r = And (l, r)
let cor l r = Or (l, r)
let cnot x = Not x

(* Each index is for something later in the array  *)
type 'v t = 'v node array

let rec check (c : 'v t) (i : index) =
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

let rec eval (f : 'v -> bool) (c : 'v t) (i : index) =
  match c.(i) with
  | Var v -> f v
  | And (l, r) -> eval f c l && eval f c r
  | Or (l, r) -> eval f c l || eval f c r
  | Not x -> not (eval f c x)

module IndexSet = Hashtbl.Make (Int)

(** c <-> ~a expressed in CNF *)
let tseytin_subexp_not c a : 'v cnf = [ [ Neg c; Neg a ]; [ Pos c; Pos a ] ]

(** c <-> (a /\ b) expressed in CNF *)
let tseytin_subexp_and c a b : 'v cnf =
  [ [ Neg a; Neg b; Pos c ]; [ Pos a; Neg c ]; [ Pos b; Neg c ] ]

(** c <-> (a \/ b) expressed in CNF *)
let tseytin_subexp_or c a b : 'v cnf =
  [ [ Pos a; Pos b; Neg c ]; [ Neg a; Pos c ]; [ Neg b; Pos c ] ]

(** https://en.wikipedia.org/wiki/Tseytin_transformation *)
let tseytin (fresh : unit -> 'v) (c : 'v t) (i : index) : 'v cnf =
  let new_vars = IndexSet.create 256 in
  let get_var_for_expr i =
    match c.(i) with
    | Var v -> v
    | _ -> (
        match IndexSet.find_opt new_vars i with
        | Some v -> v
        | None ->
            let v = fresh () in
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
let ex1 : string t =
  let p = "p" and q = "q" and r = "r" and s = "s" in
  [|
    Or (1, 7); Not 2; And (3, 6); Or (4, 5); Var p; Var q; Var r; Not 8; Var s;
  |]

let prefix_vars pre ?(start = 1) =
  let cntr = ref start in
  fun () ->
    let out = pre ^ string_of_int !cntr in
    incr cntr;
    out

let ex1_cnf = tseytin (prefix_vars "x") ex1 0

(** (~x1 /\ x2) \/ (x1 /\ ~x2) \/ (~x2 /\ x3) *)
let ex2 : string t =
  [|
    Or (1, 10);
    Or (2, 6);
    And (3, 5);
    Not 4;
    Var "x1";
    Var "x2";
    And (7, 8);
    Var "x1";
    Not 9;
    Var "x2";
    And (11, 13);
    Not 12;
    Var "x2";
    Var "x3";
  |]

let ex2_cnf = tseytin (prefix_vars "gate") ex2 0

let rec for_any = function
  | [] -> false
  | true :: _ -> true
  | false :: tl -> for_any tl

let eval_cnf (f : 'v -> bool) (c : 'v cnf) =
  List.for_all
    (fun cl ->
      List.map (function Pos v -> f v | Neg v -> not (f v)) cl |> for_any)
    c
