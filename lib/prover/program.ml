(* The Filler game as a Boolean circuit.

   [flood_fill b ...] adds gates to the [Dsl] builder [b] (mutating it) for a
   circuit whose inputs are the players' moves for a fixed number of plies,
   and returns wires of [b] for its outputs: the resulting regions and their
   sizes, and a legality wire for each ply. The board itself is a constant, so
   it is folded into the circuit.

   Conventions (matching [Filler.Board]):
   - [board.(y).(x)] is the color of row [y], column [x], an integer in
     [\[0, colors)]. [Us] starts in corner [(0, 0)] and [Opp] in
     [(rows - 1, cols - 1)].
   - [Us] moves first: ply [p] is [Us]'s move number [p / 2] if [p] is even,
     and [Opp]'s move number [p / 2] if [p] is odd. [depth] counts plies (so
     [depth = 0] means no moves; note that [Deterministic]'s [max_depth = d]
     corresponds to [d - 1] plies).
   - A move is a color, encoded in binary in [color_width colors] bits, least
     significant bit first.
   - A player's region is the connected set of squares, through 4-neighbors,
     that have the color of the player's corner and contain that corner. A
     move recolors the mover's region, which then absorbs every square of the
     new color connected to it.

   How the circuit represents the game state: only squares in a region ever
   change color, and a region's squares all have its owner's latest color. So
   the state after each ply is just a membership wire per square for each
   region, plus each player's current color (a constant initially, and the
   move bits after the player's first move). Squares outside both regions
   keep their (constant) initial colors.

   A move is legal if it encodes a color in [\[0, colors)] that is neither
   player's current color. The outputs after an illegal move are unspecified;
   combine [legal] into the final formula so that they never matter. *)

open Dsl

(** Input variables of the circuit. [Us_move (k, i)] is bit [i] of [Us]'s [k]-th
    move (both from 0), and similarly for [Opp_move]. [Aux] is for variables
    added later, e.g. by [Circuit.tseytin]. *)
type var = Us_move of int * int | Opp_move of int * int | Aux of int

(** A new generator of [Aux] variables, numbering them [Aux 0], [Aux 1], ...
    Use a fresh one for each formula, e.g.
    [Dsl.cnf_of_compiled (aux_gen ()) compiled]. Nothing in this file creates
    [Aux] variables, so they never clash with the circuit's inputs. *)
let aux_gen () : var Vars.gen =
  let n = ref 0 in
  fun () ->
    let v = Aux !n in
    incr n;
    v

(** Number of bits used to encode a color in [\[0, colors)] (at least 1) *)
let color_width colors =
  let rec go w = if 1 lsl w >= colors then w else go (w + 1) in
  max 1 (go 0)

(** The player who makes ply [p] *)
let mover p = if p mod 2 = 0 then Filler.Board.Us else Filler.Board.Opp

(** The input variables of ply [p], least significant bit first *)
let ply_vars ~colors p : var list =
  List.init (color_width colors) (fun i ->
      if p mod 2 = 0 then Us_move (p / 2, i) else Opp_move (p / 2, i))

(** The input variables of every ply, in order, with the player who chooses
    them. This is the quantifier prefix: [Us]'s blocks are existential and
    [Opp]'s are universal. *)
let quantifier_blocks ~colors ~depth : (Filler.Board.player * var list) list =
  List.init depth (fun p -> (mover p, ply_vars ~colors p))

type result = {
  us_region : wire array array;
      (** [us_region.(y).(x)]: square [(y, x)] is in [Us]'s region at the end *)
  opp_region : wire array array;  (** The same for [Opp] *)
  us_size : Bits.t;  (** Number of squares in [Us]'s region at the end *)
  opp_size : Bits.t;  (** The same for [Opp] *)
  legal : wire array;
      (** [legal.(p)]: ply [p] is legal, given the plies before it: its bits
          encode a color in [\[0, colors)] (so encodings [>= colors] are
          illegal) that is neither player's current color. Only meaningful when
          every earlier ply is legal. *)
}

(** The region of the player at [corner] on a board of constant colors *)
let initial_region (board : int array array) (y0, x0) =
  let rows = Array.length board and cols = Array.length board.(0) in
  let inside = Array.make_matrix rows cols false in
  let color = board.(y0).(x0) in
  let stack = ref [ (y0, x0) ] in
  inside.(y0).(x0) <- true;
  while !stack <> [] do
    match !stack with
    | [] -> ()
    | (y, x) :: rest ->
        stack := rest;
        List.iter
          (fun (y', x') ->
            if
              0 <= y' && y' < rows && 0 <= x' && x' < cols
              && (not inside.(y').(x'))
              && board.(y').(x') = color
            then begin
              inside.(y').(x') <- true;
              stack := (y', x') :: !stack
            end)
          [ (y + 1, x); (y - 1, x); (y, x + 1); (y, x - 1) ]
  done;
  inside

let validate ~colors ~depth (board : int array array) =
  let rows = Array.length board in
  if rows = 0 then invalid_arg "flood_fill: the board has no rows";
  let cols = Array.length board.(0) in
  if cols = 0 then invalid_arg "flood_fill: the board has no columns";
  if rows * cols < 2 then invalid_arg "flood_fill: the board needs two corners";
  if depth < 0 then
    invalid_arg
      (Printf.sprintf "flood_fill: depth should be >= 0, got %d" depth);
  if colors < 1 then
    invalid_arg
      (Printf.sprintf "flood_fill: colors should be >= 1, got %d" colors);
  Array.iteri
    (fun y row ->
      if Array.length row <> cols then
        invalid_arg (Printf.sprintf "flood_fill: row %d has the wrong length" y);
      Array.iteri
        (fun x c ->
          if c < 0 || c >= colors then
            invalid_arg
              (Printf.sprintf "flood_fill: square (%d, %d) has color %d" y x c))
        row)
    board;
  if board.(0).(0) = board.(rows - 1).(cols - 1) then
    invalid_arg "flood_fill: the corners have the same color"

(** Build the circuit for [depth] plies of Filler on [board] with [colors]
    colors. See the top of this file for the conventions.

    [b] is the builder the gates are added to, in place: pass a fresh
    [Dsl.create ()], or a builder that already holds other parts of your
    formula. Every wire in the result belongs to [b], so combine them with
    further [Dsl] operations on [b] (e.g. legality with
    [Dsl.Bits.ge_int b result.us_size s]) and then call [Dsl.compile b] on the
    final wire. Gates are hash-consed, so anything [flood_fill] builds that
    already exists in [b] is reused rather than duplicated. *)
let flood_fill (b : var Dsl.t) ~colors ~depth (board : int array array) : result
    =
  validate ~colors ~depth board;
  let rows = Array.length board and cols = Array.length board.(0) in
  let width = color_width colors in
  let us_corner = (0, 0) and opp_corner = (rows - 1, cols - 1) in
  let const_region corner =
    Array.map (Array.map const) (initial_region board corner)
  in
  let us_region = ref (const_region us_corner) in
  let opp_region = ref (const_region opp_corner) in
  let color_of (y, x) = Bits.of_int ~width board.(y).(x) in
  let us_color = ref (color_of us_corner) in
  let opp_color = ref (color_of opp_corner) in
  (* A path of newly captured squares visits each square at most once, and
     only squares outside both regions at the start can ever be captured. So
     this many rounds of growth reach a fixed point on every ply. *)
  let rounds =
    let count r =
      Array.fold_left (Array.fold_left (fun n s -> if s then n + 1 else n)) 0 r
    in
    (rows * cols)
    - count (initial_region board us_corner)
    - count (initial_region board opp_corner)
  in
  let neighbors (y, x) =
    List.filter
      (fun (y', x') -> 0 <= y' && y' < rows && 0 <= x' && x' < cols)
      [ (y + 1, x); (y - 1, x); (y, x + 1); (y, x - 1) ]
  in
  (* The mover's region after recoloring [mine] to [move]. Squares in
     [theirs] never join, even if [move] is the other player's color (which
     is illegal). *)
  let fill (mine : wire array array) (theirs : wire array array) move =
    let can_join =
      Array.init rows (fun y ->
          Array.init cols (fun x ->
              and_ b (not_ b theirs.(y).(x)) (Bits.eq_int b move board.(y).(x))))
    in
    let region = ref mine in
    for _ = 1 to rounds do
      let r = !region in
      region :=
        Array.init rows (fun y ->
            Array.init cols (fun x ->
                or_ b
                  r.(y).(x)
                  (and_ b
                     can_join.(y).(x)
                     (any b
                        (List.map
                           (fun (y', x') -> r.(y').(x'))
                           (neighbors (y, x)))))))
    done;
    !region
  in
  let legal =
    Array.init depth (fun p ->
        let move =
          Bits.vars b ~width (fun i -> List.nth (ply_vars ~colors p) i)
        in
        let legal =
          all b
            [
              not_ b (Bits.ge_int b move colors);
              not_ b (Bits.eq b move !us_color);
              not_ b (Bits.eq b move !opp_color);
            ]
        in
        (match mover p with
        | Filler.Board.Us ->
            us_region := fill !us_region !opp_region move;
            us_color := move
        | Filler.Board.Opp ->
            opp_region := fill !opp_region !us_region move;
            opp_color := move);
        legal)
  in
  let size r =
    Bits.popcount b (List.concat_map Array.to_list (Array.to_list r))
  in
  {
    us_region = !us_region;
    opp_region = !opp_region;
    us_size = size !us_region;
    opp_size = size !opp_region;
    legal;
  }

(** The matrix of the prenex formula:

    [legal x_1 /\ (legal x_2 -> legal x_3 /\ (legal x_4 -> ... /\ (legal x_depth
     -> us_size >= threshold)))], or the same but ending in
    [... legal x_(depth-1) -> (legal x_depth /\ us_size >= threshold) ].

    Returns the output wire. The builder input should probably just be
    [Dsl.create ()]. *)
let matrix (b : var Dsl.t) ~colors ~depth ~threshold (board : int array array) =
  let { us_size; legal } = flood_fill b ~colors ~depth board in
  let out_wire = ref (Bits.ge_int b us_size threshold) in
  for i = depth - 1 downto 0 do
    out_wire :=
      match mover i with
      | Filler.Board.Us -> and_ b legal.(i) !out_wire
      | Filler.Board.Opp -> implies b legal.(i) !out_wire
  done;
  !out_wire

(** The compiled program. See [matrix]. *)
let compiled ~colors ~depth ~threshold (board : int array array) =
  let b = Dsl.create () in
  let out_wire = matrix b ~colors ~depth ~threshold board in
  Dsl.compile b out_wire
