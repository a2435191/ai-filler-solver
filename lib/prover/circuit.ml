(* Boolean circuit *)
type index = int

type circuit_node =
  | Var of Var.t
  | And of (index * index)
  | Or of (index * index)
  | Not of index

let cvar v = Var v
let cand l r = And (l, r)
let cor l r = Or (l, r)
let cnot x = Not x

(* Each index is for something later in the array  *)
type circuit = circuit_node array

let rec eval (f : Var.t -> bool) (c : circuit) (i : index) =
  assert (0 <= i && i < Array.length c);
  match c.(i) with
  | Var v -> f v
  | And (l, r) ->
      assert (l > i);
      assert (r > i);
      eval f c l && eval f c r
  | Or (l, r) ->
      assert (l > i);
      assert (r > i);
      eval f c l || eval f c r
  | Not x ->
      assert (x > i);
      not (eval f c x)
