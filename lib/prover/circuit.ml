open Cnf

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

(** Checks every node reachable from [i]. Each node is visited once, so this is
    linear in the size of the circuit even when subcircuits are shared. *)
let check (c : 'v t) (i : index) =
  let n = Array.length c in
  let visited = Array.make n false in
  let rec go i =
    if i < 0 || i >= n then
      invalid_arg (Printf.sprintf "Index %d is out of range" i);
    if not visited.(i) then begin
      visited.(i) <- true;
      match c.(i) with
      | Var _ -> ()
      | And (l, r) | Or (l, r) ->
          if l <= i || r <= i then begin
            let side, j = if l <= i then ("left", l) else ("right", r) in
            invalid_arg
              (Printf.sprintf
                 "The %s subformula at index %d references index %d (not later)"
                 side i j)
          end;
          go l;
          go r
      | Not x ->
          if x <= i then
            invalid_arg
              (Printf.sprintf
                 "The subformula at index %d references index %d (not later)" i
                 x);
          go x
    end
  in
  go i

(** Evaluates the node at [i]. Each node's value is memoized, so this is linear
    in the size of the circuit even when subcircuits are shared. *)
let eval (f : 'v -> bool) (c : 'v t) (i : index) =
  let memo = Array.make (Array.length c) None in
  let rec go i =
    match memo.(i) with
    | Some b -> b
    | None ->
        let b =
          match c.(i) with
          | Var v -> f v
          | And (l, r) -> go l && go r
          | Or (l, r) -> go l || go r
          | Not x -> not (go x)
        in
        memo.(i) <- Some b;
        b
  in
  go i

(** c <-> ~a expressed in CNF *)
let tseytin_subexp_not c a : 'v cnf = [ [ Neg c; Neg a ]; [ Pos c; Pos a ] ]

(** c <-> (a /\ b) expressed in CNF *)
let tseytin_subexp_and c a b : 'v cnf =
  [ [ Neg a; Neg b; Pos c ]; [ Pos a; Neg c ]; [ Pos b; Neg c ] ]

(** c <-> (a \/ b) expressed in CNF *)
let tseytin_subexp_or c a b : 'v cnf =
  [ [ Pos a; Pos b; Neg c ]; [ Neg a; Pos c ]; [ Neg b; Pos c ] ]

(** https://en.wikipedia.org/wiki/Tseytin_transformation. Returns the <=3-CNF
    anda mapping from indices in [c] to the new variable names. For [Var] nodes,
    the same name is used. *)
let tseytin (gen : 'v Vars.gen) (c : 'v t) (i : index) :
    'v cnf * 'v option array =
  let new_vars = Array.make (Array.length c) None in
  let get_var_for_expr i =
    match c.(i) with
    | Var v ->
        (* Only needed for the returned mappings *)
        new_vars.(i) <- Some v;
        v
    | _ -> (
        match new_vars.(i) with
        | Some v -> v
        | None ->
            let v = gen () in
            new_vars.(i) <- Some v;
            v)
  in
  let rec go i =
    if Option.is_some new_vars.(i) then []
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
  ([ Pos head_var ] :: constraint_subexps, new_vars)

let eval_cnf (f : 'v -> bool) (c : 'v cnf) =
  List.for_all (List.exists (function Pos v -> f v | Neg v -> not (f v))) c
