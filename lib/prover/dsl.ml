(* A small DSL for building Boolean circuits, and a compiler to [Circuit.t].

   Circuits are built imperatively in a builder: each operation appends a gate
   and returns a [wire] naming it. Because a wire is just a handle, sharing is
   automatic and composing circuits is ordinary function composition, e.g. a
   function [b -> wire -> wire] can be applied to the output of another.

   The builder stores gates in creation order, so every gate only refers to
   gates created before it. [Circuit.t] uses the opposite convention (children
   have larger indices, the root is at 0), so [compile] keeps only the gates
   reachable from the root and reverses their order.

   Operations simplify as they go:
   - constants are folded away, so circuits never contain constant nodes;
   - identical gates are hash-consed, so building the same gate twice returns
     the same wire;
   - a few local identities are applied ([not (not x) = x], [x && x = x],
     [x && not x = false], and the duals for [||]).

   Everything here is linear-time and non-recursive in the size of the circuit,
   so deep circuits (e.g. many rounds of flood fill) are fine. *)

type index = int

type wire =
  | Const of bool
  | Gate of index  (** A constant, or the gate with the given builder index *)

type 'v t = {
  mutable nodes : 'v Circuit.node array;
      (** Gates in creation order; children have smaller indices *)
  mutable size : int;  (** Number of gates in [nodes] *)
  table : ('v Circuit.node, index) Hashtbl.t;  (** For hash-consing *)
}
(** A circuit builder over variables of type ['v] *)

let create () = { nodes = [||]; size = 0; table = Hashtbl.create 1024 }

(** Number of gates created so far *)
let size b = b.size

let get b i = b.nodes.(i)

(** Return the wire for [node], creating it only if an identical gate does not
    already exist *)
let add b (node : 'v Circuit.node) : wire =
  match Hashtbl.find_opt b.table node with
  | Some i -> Gate i
  | None ->
      if b.size = Array.length b.nodes then begin
        let bigger = Array.make (max 16 (2 * b.size)) node in
        Array.blit b.nodes 0 bigger 0 b.size;
        b.nodes <- bigger
      end;
      let i = b.size in
      b.nodes.(i) <- node;
      b.size <- i + 1;
      Hashtbl.add b.table node i;
      Gate i

(* ------------------------------------------------------------------------ *)
(* Gates                                                                    *)
(* ------------------------------------------------------------------------ *)

let tt = Const true
let ff = Const false
let const x = Const x
let var b v = add b (Circuit.Var v)

let not_ b = function
  | Const x -> Const (not x)
  | Gate i -> (
      match get b i with Circuit.Not j -> Gate j | _ -> add b (Circuit.Not i))

(** [complementary b i j] is [true] if gate [i] is [not j] or vice versa *)
let complementary b i j =
  (match get b i with Circuit.Not k -> k = j | _ -> false)
  || match get b j with Circuit.Not k -> k = i | _ -> false

let and_ b x y =
  match (x, y) with
  | Const false, _ | _, Const false -> ff
  | Const true, z | z, Const true -> z
  | Gate i, Gate j ->
      if i = j then x
      else if complementary b i j then ff
      else add b (Circuit.And (min i j, max i j))

let or_ b x y =
  match (x, y) with
  | Const true, _ | _, Const true -> tt
  | Const false, z | z, Const false -> z
  | Gate i, Gate j ->
      if i = j then x
      else if complementary b i j then tt
      else add b (Circuit.Or (min i j, max i j))

let implies b x y = or_ b (not_ b x) y
let xor b x y = or_ b (and_ b x (not_ b y)) (and_ b (not_ b x) y)
let iff b x y = not_ b (xor b x y)

(** [ite b c x y] is [x] if [c] holds, otherwise [y] *)
let ite b c x y =
  match c with
  | Const true -> x
  | Const false -> y
  | Gate _ -> if x = y then x else or_ b (and_ b c x) (and_ b (not_ b c) y)

(** Combine a list with a balanced tree of [op], so the depth is logarithmic *)
let rec balanced op empty = function
  | [] -> empty
  | [ x ] -> x
  | xs ->
      let rec pairs = function
        | x :: y :: rest -> op x y :: pairs rest
        | rest -> rest
      in
      balanced op empty (pairs xs)

(** Conjunction of a list ([true] if empty) *)
let all b xs = balanced (and_ b) tt xs

(** Disjunction of a list ([false] if empty) *)
let any b xs = balanced (or_ b) ff xs

(* ------------------------------------------------------------------------ *)
(* Evaluation and compilation                                               *)
(* ------------------------------------------------------------------------ *)

(** [reachable b roots] marks the gates reachable from any of [roots]. Gates
    only point to earlier gates, so one backwards pass suffices. *)
let reachable b roots =
  let marked = Array.make b.size false in
  List.iter (function Gate i -> marked.(i) <- true | Const _ -> ()) roots;
  for i = b.size - 1 downto 0 do
    if marked.(i) then
      match get b i with
      | Circuit.Var _ -> ()
      | Circuit.Not j -> marked.(j) <- true
      | Circuit.And (j, k) | Circuit.Or (j, k) ->
          marked.(j) <- true;
          marked.(k) <- true
  done;
  marked

(** [eval_many b f ws] evaluates each wire in [ws] under the assignment [f].
    Only variables reachable from [ws] are passed to [f]. *)
let eval_many b (f : 'v -> bool) (ws : wire list) : bool list =
  let marked = reachable b ws in
  let value = Array.make b.size false in
  for i = 0 to b.size - 1 do
    if marked.(i) then
      value.(i) <-
        (match get b i with
        | Circuit.Var v -> f v
        | Circuit.Not j -> not value.(j)
        | Circuit.And (j, k) -> value.(j) && value.(k)
        | Circuit.Or (j, k) -> value.(j) || value.(k))
  done;
  List.map (function Const x -> x | Gate i -> value.(i)) ws

let eval b f w = List.hd (eval_many b f [ w ])

type 'v compiled =
  | Constant of bool  (** The output does not depend on any variable *)
  | Circuit of 'v Circuit.t  (** The root is at index 0 *)

(** Compile the gates reachable from [w] into a [Circuit.t] with root 0. The
    order of the remaining gates is reversed, so children have larger indices
    than their parents. *)
let compile b (w : wire) : 'v compiled =
  match w with
  | Const x -> Constant x
  | Gate root ->
      let marked = reachable b [ w ] in
      (* new_index.(i) is the number of reachable gates in (i, root] *)
      let new_index = Array.make (root + 1) (-1) in
      let count = ref 0 in
      for i = root downto 0 do
        if marked.(i) then begin
          new_index.(i) <- !count;
          incr count
        end
      done;
      let circuit = Array.make !count (Circuit.Not 0) in
      for i = 0 to root do
        if marked.(i) then
          circuit.(new_index.(i)) <-
            (match get b i with
            | Circuit.Var v -> Circuit.Var v
            | Circuit.Not j -> Circuit.Not new_index.(j)
            | Circuit.And (j, k) -> Circuit.And (new_index.(j), new_index.(k))
            | Circuit.Or (j, k) -> Circuit.Or (new_index.(j), new_index.(k)))
      done;
      Circuit circuit

let cnf_of_compiled gen = function
  | Constant b -> ((if b then Circuit.cnf_true else Circuit.cnf_false), [||])
  | Circuit c -> Circuit.tseytin gen c 0

(* ------------------------------------------------------------------------ *)
(* Unsigned bit vectors                                                     *)
(* ------------------------------------------------------------------------ *)

(** Unsigned integers as lists of wires, least significant bit first *)
module Bits = struct
  type t = wire list

  (** [true] if [n] is nonnegative and fits in [width] bits *)
  let fits ~width n = n >= 0 && (width >= Sys.int_size - 1 || n lsr width = 0)

  (** The [width]-bit representation of [n]. Raises if [n] does not fit. *)
  let of_int ~width n : t =
    if not (fits ~width n) then
      invalid_arg (Printf.sprintf "%d does not fit in %d bits" n width);
    List.init width (fun k -> const ((n lsr k) land 1 = 1))

  (** Fresh variables [mk 0], ..., [mk (width - 1)], least significant first *)
  let vars b ~width (mk : int -> 'v) : t =
    List.init width (fun k -> var b (mk k))

  (** Pad the shorter of two vectors with zeros *)
  let pad (x : t) (y : t) : t * t =
    let n = max (List.length x) (List.length y) in
    let ext z = z @ List.init (n - List.length z) (fun _ -> ff) in
    (ext x, ext y)

  (** Sum and carry of a full adder *)
  let full_add b x y c =
    let s = xor b (xor b x y) c in
    let carry = or_ b (and_ b x y) (and_ b c (xor b x y)) in
    (s, carry)

  (** [add b x y] is [x + y], one bit wider than the wider input *)
  let add b (x : t) (y : t) : t =
    let x, y = pad x y in
    let rec go c = function
      | [], [] -> [ c ]
      | xi :: xs, yi :: ys ->
          let s, c' = full_add b xi yi c in
          s :: go c' (xs, ys)
      | _ -> assert false
    in
    go ff (x, y)

  (** Remove leading (most significant) constant-false bits *)
  let trim (x : t) : t =
    let rec drop = function Const false :: rest -> drop rest | rest -> rest in
    List.rev (drop (List.rev x))

  (** The number of true wires in [ws], as a bit vector *)
  let popcount b (ws : wire list) : t =
    let rec go = function
      | [] -> []
      | [ x ] -> x
      | xs ->
          let rec pairs = function
            | x :: y :: rest -> trim (add b x y) :: pairs rest
            | rest -> rest
          in
          go (pairs xs)
    in
    go (List.map (fun w -> [ w ]) ws)

  (** [eq b x y] is [x = y] *)
  let eq b (x : t) (y : t) : wire =
    let x, y = pad x y in
    all b (List.map2 (iff b) x y)

  (** [ge b x y] is [x >= y] (unsigned) *)
  let ge b (x : t) (y : t) : wire =
    let x, y = pad x y in
    (* scan from the least significant bit: [acc] is [x mod 2^k >= y mod 2^k] *)
    List.fold_left2
      (fun acc xi yi ->
        or_ b (and_ b xi (not_ b yi)) (and_ b (iff b xi yi) acc))
      tt x y

  (** [eq_int b x n] is [x = n]. [false] if [n] is negative or does not fit in
      the width of [x]. *)
  let eq_int b (x : t) n =
    let width = List.length x in
    if fits ~width n then eq b x (of_int ~width n) else ff

  (** [ge_int b x n] is [x >= n]. [true] for [n <= 0]; [false] if [n] does not
      fit in the width of [x]. *)
  let ge_int b (x : t) n =
    let width = List.length x in
    if n <= 0 then tt
    else if not (fits ~width n) then ff
    else ge b x (of_int ~width n)

  (** [ite b c x y] is [x] if [c] holds, otherwise [y], bitwise *)
  let ite b c (x : t) (y : t) : t =
    let x, y = pad x y in
    List.map2 (ite b c) x y

  (** Evaluate a bit vector to an integer *)
  let eval b f (x : t) : int =
    List.fold_right
      (fun bit acc -> (2 * acc) + if bit then 1 else 0)
      (eval_many b f x) 0
end
