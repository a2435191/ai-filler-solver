(* Tests for [Prover.Program], the Filler game as a circuit.

   The circuit from [Program.flood_fill] is evaluated on concrete move
   sequences and compared with:
   - [Sim], a direct simulation of the game on integer boards, on small
     random boards with varying sizes and numbers of colors; and
   - [Filler.Board_with_cache], on random full-size boards.

   The full quantified formula, with [Program.matrix] as its matrix, is also
   evaluated by brute force and compared with minimax over legal moves.

   Regions and sizes are compared only after sequences of legal moves (the
   circuit's outputs are unspecified otherwise); legality is compared at every
   ply whose earlier plies are legal, including on illegal move encodings.

   Run with [dune test], or [dune exec test/test_program.exe] for this file
   alone. *)

open Prover
open Program

let () = Random.init 29

(* ------------------------------------------------------------------------ *)
(* Reference simulation                                                     *)
(* ------------------------------------------------------------------------ *)

module Sim = struct
  let corner board = function
    | Filler.Board.Us -> (0, 0)
    | Filler.Board.Opp -> (Array.length board - 1, Array.length board.(0) - 1)

  (** The region of [player], as a matrix of booleans *)
  let region board player =
    let rows = Array.length board and cols = Array.length board.(0) in
    let inside = Array.make_matrix rows cols false in
    let y0, x0 = corner board player in
    let color = board.(y0).(x0) in
    let rec go (y, x) =
      if
        0 <= y && y < rows && 0 <= x && x < cols
        && (not inside.(y).(x))
        && board.(y).(x) = color
      then begin
        inside.(y).(x) <- true;
        List.iter go [ (y + 1, x); (y - 1, x); (y, x + 1); (y, x - 1) ]
      end
    in
    go (y0, x0);
    inside

  let size r =
    Array.fold_left (Array.fold_left (fun n s -> if s then n + 1 else n)) 0 r

  let corner_color board player =
    let y, x = corner board player in
    board.(y).(x)

  let legal ~colors board k =
    0 <= k && k < colors
    && k <> corner_color board Filler.Board.Us
    && k <> corner_color board Filler.Board.Opp

  (** Recolor [player]'s region to [k] *)
  let play board player k =
    let r = region board player in
    Array.mapi
      (fun y row -> Array.mapi (fun x c -> if r.(y).(x) then k else c) row)
      board
end

(* ------------------------------------------------------------------------ *)
(* Helpers                                                                  *)
(* ------------------------------------------------------------------------ *)

(** Who moves at ply [p], defined independently of [Program.mover] *)
let player_at p = if p mod 2 = 0 then Filler.Board.Us else Filler.Board.Opp

(** The assignment to the input variables that plays [moves] (one per ply) *)
let assignment (moves : int array) = function
  | Us_move (k, i) -> (moves.(2 * k) lsr i) land 1 = 1
  | Opp_move (k, i) -> (moves.((2 * k) + 1) lsr i) land 1 = 1
  | Aux _ -> invalid_arg "assignment: Aux"

let random_board ~rows ~cols ~colors =
  let board =
    Array.init rows (fun _ -> Array.init cols (fun _ -> Random.int colors))
  in
  let c = board.(rows - 1).(cols - 1) in
  if board.(0).(0) = c then
    board.(0).(0) <- (c + 1 + Random.int (colors - 1)) mod colors;
  board

(** A random sequence of [depth] legal moves *)
let random_legal_moves ~colors ~depth board =
  let board = ref board in
  Array.init depth (fun p ->
      let legal =
        List.filter (Sim.legal ~colors !board) (List.init colors Fun.id)
      in
      let k = List.nth legal (Random.int (List.length legal)) in
      board := Sim.play !board (player_at p) k;
      k)

let matrix_to_list m = List.concat_map Array.to_list (Array.to_list m)

(** Check the circuit [r] against [Sim] on [moves], which may include illegal
    moves and encodings *)
let check_against_sim ~colors b (r : result) board (moves : int array) =
  let f = assignment moves in
  let ev w = Dsl.eval b f w in
  let state = ref board in
  let all_legal = ref true in
  Array.iteri
    (fun p k ->
      if !all_legal then begin
        let expected = Sim.legal ~colors !state k in
        Alcotest.(check bool)
          (Printf.sprintf "legal at ply %d" p)
          expected
          (ev r.legal.(p));
        if expected then state := Sim.play !state (player_at p) k
        else all_legal := false
      end)
    moves;
  if !all_legal then begin
    let check_region name player wires =
      let expected = Sim.region !state player in
      Alcotest.(check (list bool))
        name (matrix_to_list expected)
        (Dsl.eval_many b f (matrix_to_list wires));
      Alcotest.(check int)
        (name ^ " size") (Sim.size expected)
        (Dsl.Bits.eval b f
           (match player with
           | Filler.Board.Us -> r.us_size
           | Filler.Board.Opp -> r.opp_size))
    in
    check_region "Us region" Filler.Board.Us r.us_region;
    check_region "Opp region" Filler.Board.Opp r.opp_region
  end

(* ------------------------------------------------------------------------ *)
(* Tests                                                                    *)
(* ------------------------------------------------------------------------ *)

let small_board_tests =
  [
    ( "matches the simulation on random legal games",
      `Quick,
      fun () ->
        for _ = 1 to 60 do
          let rows = 1 + Random.int 4 and cols = 2 + Random.int 3 in
          let colors = 3 + Random.int 3 and depth = Random.int 5 in
          let board = random_board ~rows ~cols ~colors in
          let b = Dsl.create () in
          let r = flood_fill b ~colors ~depth board in
          for _ = 1 to 10 do
            check_against_sim ~colors b r board
              (random_legal_moves ~colors ~depth board)
          done
        done );
    ( "matches the simulation on every move sequence",
      `Quick,
      fun () ->
        (* includes illegal colors and encodings >= colors *)
        List.iter
          (fun (board, colors) ->
            let depth = 3 in
            let b = Dsl.create () in
            let r = flood_fill b ~colors ~depth board in
            let n = 1 lsl color_width colors in
            for code = 0 to (n * n * n) - 1 do
              check_against_sim ~colors b r board
                [| code mod n; code / n mod n; code / n / n |]
            done)
          [
            ([| [| 0; 1; 2 |]; [| 2; 0; 1 |]; [| 1; 1; 3 |] |], 4);
            ([| [| 0; 0; 1; 2 |]; [| 1; 2; 2; 1 |] |], 3);
            ([| [| 4; 2; 2; 0; 1 |] |], 5);
          ] );
    ( "depth 0 gives the initial regions as constants",
      `Quick,
      fun () ->
        let board = [| [| 0; 0; 1 |]; [| 2; 0; 1 |]; [| 2; 1; 1 |] |] in
        let b = Dsl.create () in
        let r = flood_fill b ~colors:3 ~depth:0 board in
        Alcotest.(check int) "no gates" 0 (Dsl.size b);
        Alcotest.(check int)
          "Us size" 3
          (Dsl.Bits.eval b (fun _ -> assert false) r.us_size);
        Alcotest.(check int)
          "Opp size" 4
          (Dsl.Bits.eval b (fun _ -> assert false) r.opp_size) );
  ]

module B = Filler.Board_with_cache
module BM = Filler.Board.Make (B)

let full_board_tests =
  [
    ( "matches Board_with_cache on random full-size games",
      `Quick,
      fun () ->
        let colors = Filler.Color.count and depth = 4 in
        for _ = 1 to 5 do
          let squares = Filler.IO.random_squares () in
          let board = Array.map (Array.map Filler.Color.to_enum) squares in
          let b = Dsl.create () in
          let r = flood_fill b ~colors ~depth board in
          for _ = 1 to 10 do
            let moves = random_legal_moves ~colors ~depth board in
            let final =
              Array.to_list moves
              |> List.mapi (fun p k -> (p, k))
              |> List.fold_left
                   (fun board (p, k) ->
                     let c = List.nth Filler.Color.all k in
                     Alcotest.(check bool)
                       "legal in Board" true (BM.is_valid_move board c);
                     B.move board c (player_at p))
                   (B.of_squares squares)
            in
            let f = assignment moves in
            Alcotest.(check int)
              "Us size"
              (B.region_size final Filler.Board.Us)
              (Dsl.Bits.eval b f r.us_size);
            Alcotest.(check int)
              "Opp size"
              (B.region_size final Filler.Board.Opp)
              (Dsl.Bits.eval b f r.opp_size);
            Array.iter
              (fun w -> Alcotest.(check bool) "legal" true (Dsl.eval b f w))
              r.legal
          done
        done );
    ( "compiles to a well-formed circuit over move variables",
      `Quick,
      fun () ->
        let colors = Filler.Color.count and depth = 4 in
        let board =
          Array.map
            (Array.map Filler.Color.to_enum)
            (Filler.IO.random_squares ())
        in
        let b = Dsl.create () in
        let r = flood_fill b ~colors ~depth board in
        let out =
          Dsl.and_ b
            (Dsl.all b (Array.to_list r.legal))
            (Dsl.Bits.ge_int b r.us_size 10)
        in
        match Dsl.compile b out with
        | Dsl.Constant _ -> Alcotest.fail "unexpected constant"
        | Dsl.Circuit c ->
            Circuit.check c 0;
            let width = color_width colors in
            Array.iter
              (function
                | Circuit.Var (Us_move (k, i)) | Circuit.Var (Opp_move (k, i))
                  ->
                    Alcotest.(check bool)
                      "move index in range" true
                      (0 <= k && 2 * k < depth && 0 <= i && i < width)
                | Circuit.Var (Aux _) -> Alcotest.fail "Aux variable"
                | _ -> ())
              c );
  ]

let encoding_tests =
  [
    ( "color_width",
      `Quick,
      fun () ->
        List.iter
          (fun (colors, w) ->
            Alcotest.(check int) (string_of_int colors) w (color_width colors))
          [ (1, 1); (2, 1); (3, 2); (4, 2); (5, 3); (6, 3); (8, 3); (9, 4) ] );
    ( "quantifier_blocks",
      `Quick,
      fun () ->
        let blocks = quantifier_blocks ~colors:6 ~depth:3 in
        Alcotest.(check bool)
          "blocks" true
          (blocks
          = [
              ( Filler.Board.Us,
                [ Us_move (0, 0); Us_move (0, 1); Us_move (0, 2) ] );
              ( Filler.Board.Opp,
                [ Opp_move (0, 0); Opp_move (0, 1); Opp_move (0, 2) ] );
              ( Filler.Board.Us,
                [ Us_move (1, 0); Us_move (1, 1); Us_move (1, 2) ] );
            ]) );
    ( "invalid boards are rejected",
      `Quick,
      fun () ->
        let rejects msg board =
          Alcotest.check_raises msg (Invalid_argument msg) (fun () ->
              ignore (flood_fill (Dsl.create ()) ~colors:3 ~depth:1 board))
        in
        rejects "flood_fill: the corners have the same color"
          [| [| 0; 1; 0 |] |];
        rejects "flood_fill: square (0, 1) has color 3" [| [| 0; 3; 1 |] |];
        rejects "flood_fill: row 1 has the wrong length"
          [| [| 0; 1 |]; [| 2 |] |];
        rejects "flood_fill: the board needs two corners" [| [| 0 |] |] );
  ]

(* ------------------------------------------------------------------------ *)
(* The matrix of the quantified formula                                     *)
(* ------------------------------------------------------------------------ *)

(** The number of squares [Us] can guarantee within [depth - p] more plies from
    [board], by plain minimax over legal moves *)
let rec minimax ~colors ~depth board p =
  if p = depth then Sim.size (Sim.region board Filler.Board.Us)
  else
    let values =
      List.init colors Fun.id
      |> List.filter (Sim.legal ~colors board)
      |> List.map (fun k ->
          minimax ~colors ~depth (Sim.play board (player_at p) k) (p + 1))
    in
    match player_at p with
    | Filler.Board.Us -> List.fold_left max min_int values
    | Filler.Board.Opp -> List.fold_left min max_int values

(** The truth value of the quantified formula with matrix [out]: every encoding
    of every ply, existential for [Us] and universal for [Opp] *)
let brute_force_qbf ~colors ~depth b out =
  let codes = List.init (1 lsl color_width colors) Fun.id in
  let moves = Array.make depth 0 in
  let rec go p =
    if p = depth then Dsl.eval b (assignment moves) out
    else
      let value k =
        moves.(p) <- k;
        go (p + 1)
      in
      match player_at p with
      | Filler.Board.Us -> List.exists value codes
      | Filler.Board.Opp -> List.for_all value codes
  in
  go 0

let matrix_tests =
  [
    ( "the quantified formula agrees with minimax",
      `Quick,
      fun () ->
        for _ = 1 to 100 do
          let rows = 1 + Random.int 3 and cols = 2 + Random.int 3 in
          let colors = 3 + Random.int 2 and depth = Random.int 4 in
          let board = random_board ~rows ~cols ~colors in
          let best = minimax ~colors ~depth board 0 in
          for threshold = best - 1 to best + 1 do
            let b = Dsl.create () in
            let out = matrix b ~colors ~depth ~threshold board in
            Alcotest.(check bool)
              (Printf.sprintf "threshold %d (best %d)" threshold best)
              (best >= threshold)
              (brute_force_qbf ~colors ~depth b out)
          done
        done );
    ( "compiled agrees with matrix",
      `Quick,
      fun () ->
        for _ = 1 to 20 do
          let colors = 3 + Random.int 3 and depth = 1 + Random.int 4 in
          let board = random_board ~rows:3 ~cols:4 ~colors in
          let threshold = 1 + Random.int 12 in
          let b = Dsl.create () in
          let out = matrix b ~colors ~depth ~threshold board in
          let c = compiled ~colors ~depth ~threshold board in
          for _ = 1 to 20 do
            let moves =
              Array.init depth (fun _ -> Random.int (1 lsl color_width colors))
            in
            let f = assignment moves in
            let expected = Dsl.eval b f out in
            match c with
            | Dsl.Constant x -> Alcotest.(check bool) "constant" expected x
            | Dsl.Circuit c ->
                Alcotest.(check bool) "circuit" expected (Circuit.eval f c 0)
          done
        done );
    ( "depth 0 compiles to a constant",
      `Quick,
      fun () ->
        (* Us's region is {(0, 0)} and nothing can change it *)
        let board = [| [| 0; 1; 2 |]; [| 2; 0; 1 |] |] in
        let is_constant x = function
          | Dsl.Constant y -> x = y
          | Dsl.Circuit _ -> false
        in
        Alcotest.(check bool)
          "threshold 1" true
          (is_constant true (compiled ~colors:3 ~depth:0 ~threshold:1 board));
        Alcotest.(check bool)
          "threshold 2" true
          (is_constant false (compiled ~colors:3 ~depth:0 ~threshold:2 board))
    );
  ]

let () =
  Alcotest.run "Program"
    [
      ("small boards", small_board_tests);
      ("full-size boards", full_board_tests);
      ("matrix", matrix_tests);
      ("encoding", encoding_tests);
    ]
