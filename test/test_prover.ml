(* Tests for the [Prover] library.

   - [Circuit]: [check], [eval] and [tseytin] are tested on random circuits
     with shared subcircuits. [eval] is compared against [ref_eval], a naive
     evaluator that expands the DAG into a tree, and the CNF from [tseytin] is
     checked by brute force over its auxiliary variables.
   - [Vars]: generators produce the expected, distinct names.
   - [Deterministic]: certificates from the honest prover are accepted, and
     tampered ones are rejected.

   Run with [dune test], or [dune exec test/test_prover.exe] for this file
   alone. *)

open Prover
open Cnf

let () = Random.init 17

(* ------------------------------------------------------------------------ *)
(* Circuit helpers                                                          *)
(* ------------------------------------------------------------------------ *)

let inputs = [ "a"; "b"; "c"; "d"; "e" ]
let n_inputs = List.length inputs

(** All [2^n_inputs] assignments to [inputs] *)
let assignments : (string -> bool) list =
  List.init (1 lsl n_inputs) (fun mask v ->
      let rec idx i = function
        | [] -> invalid_arg ("not an input: " ^ v)
        | h :: t -> if h = v then i else idx (i + 1) t
      in
      (mask lsr idx 0 inputs) land 1 = 1)

(** A random circuit with [n_gates] gates followed by one [Var] node per input.
    Every gate references strictly later indices, and children are chosen
    independently, so subcircuits are typically shared. *)
let random_circuit n_gates : string Circuit.t =
  let n = n_gates + n_inputs in
  let later i = i + 1 + Random.int (n - i - 1) in
  Array.init n (fun i ->
      if i >= n_gates then Circuit.Var (List.nth inputs (i - n_gates))
      else
        match Random.int 3 with
        | 0 -> Circuit.Not (later i)
        | 1 -> Circuit.And (later i, later i)
        | _ -> Circuit.Or (later i, later i))

(** At most 9 gates, so at most 9 auxiliary variables to brute-force *)
let random_circuits = List.init 200 (fun _ -> random_circuit (1 + Random.int 9))

(** Exponential on shared circuits, but obviously correct *)
let rec ref_eval f (c : 'v Circuit.t) i =
  match c.(i) with
  | Circuit.Var v -> f v
  | Circuit.And (l, r) -> ref_eval f c l && ref_eval f c r
  | Circuit.Or (l, r) -> ref_eval f c l || ref_eval f c r
  | Circuit.Not x -> not (ref_eval f c x)

(** [Var "a"] at index [depth], and [depth] gates above it, each of which uses
    the next gate twice. Expanded into a tree this has [2^depth] leaves. *)
let shared_chain depth : string Circuit.t =
  Array.init (depth + 1) (fun i ->
      if i = depth then Circuit.Var "a" else Circuit.And (i + 1, i + 1))

(** [reachable c i] marks the nodes reachable from [i] (including [i]) *)
let reachable (c : 'v Circuit.t) i =
  let seen = Array.make (Array.length c) false in
  let rec go i =
    if not seen.(i) then begin
      seen.(i) <- true;
      match c.(i) with
      | Circuit.Var _ -> ()
      | Circuit.Not x -> go x
      | Circuit.And (l, r) | Circuit.Or (l, r) ->
          go l;
          go r
    end
  in
  go i;
  seen

let cnf_vars (cnf : 'v cnf) =
  List.concat_map (List.map (function Pos v | Neg v -> v)) cnf
  |> List.sort_uniq compare

(* ------------------------------------------------------------------------ *)
(* Circuit.check                                                            *)
(* ------------------------------------------------------------------------ *)

let check_raises msg c () =
  Alcotest.check_raises "error message" (Invalid_argument msg) (fun () ->
      Circuit.check c 0)

let check_tests =
  [
    ( "accepts random circuits",
      `Quick,
      fun () -> List.iter (fun c -> Circuit.check c 0) random_circuits );
    ( "bad left child",
      `Quick,
      check_raises
        "The left subformula at index 0 references index 0 (not later)"
        [| Circuit.Or (0, 1); Circuit.Var "a" |] );
    ( "bad right child",
      `Quick,
      check_raises
        "The right subformula at index 0 references index 0 (not later)"
        [| Circuit.And (1, 0); Circuit.Var "a" |] );
    ( "bad Not child",
      `Quick,
      check_raises "The subformula at index 0 references index 0 (not later)"
        [| Circuit.Not 0 |] );
    ( "index out of range",
      `Quick,
      check_raises "Index 5 is out of range"
        [| Circuit.And (1, 5); Circuit.Var "a" |] );
    ( "error in a shared subcircuit",
      `Quick,
      check_raises "The subformula at index 2 references index 1 (not later)"
        [| Circuit.And (1, 2); Circuit.Not 2; Circuit.Not 1 |] );
    ( "linear on a deep shared chain",
      `Quick,
      fun () -> Circuit.check (shared_chain 200) 0 );
  ]

(* ------------------------------------------------------------------------ *)
(* Circuit.eval                                                             *)
(* ------------------------------------------------------------------------ *)

let eval_tests =
  [
    ( "agrees with the naive evaluator",
      `Quick,
      fun () ->
        List.iter
          (fun c ->
            List.iter
              (fun f ->
                Alcotest.(check bool)
                  "eval" (ref_eval f c 0) (Circuit.eval f c 0))
              assignments)
          random_circuits );
    ( "evaluates from an inner index",
      `Quick,
      fun () ->
        let c =
          [|
            Circuit.Not 1; Circuit.And (2, 3); Circuit.Var "a"; Circuit.Var "b";
          |]
        in
        let f v = v = "a" in
        Alcotest.(check bool) "root" true (Circuit.eval f c 0);
        Alcotest.(check bool) "inner" false (Circuit.eval f c 1) );
    ( "linear on a deep shared chain",
      `Quick,
      fun () ->
        let c = shared_chain 200 in
        Alcotest.(check bool) "a = true" true (Circuit.eval (fun _ -> true) c 0);
        Alcotest.(check bool)
          "a = false" false
          (Circuit.eval (fun _ -> false) c 0) );
  ]

(* ------------------------------------------------------------------------ *)
(* Circuit.tseytin and Circuit.eval_cnf                                     *)
(* ------------------------------------------------------------------------ *)

(** For a fixed input assignment [f], the number of assignments to the auxiliary
    variables of [cnf] that satisfy it *)
let count_satisfying f cnf =
  let aux = List.filter (fun v -> not (List.mem v inputs)) (cnf_vars cnf) in
  let k = List.length aux in
  let count = ref 0 in
  for mask = 0 to (1 lsl k) - 1 do
    let g v =
      let rec idx i = function
        | [] -> f v
        | h :: t -> if h = v then (mask lsr i) land 1 = 1 else idx (i + 1) t
      in
      idx 0 aux
    in
    if Circuit.eval_cnf g cnf then incr count
  done;
  !count

let tseytin_tests =
  [
    ( "satisfiable by exactly one aux assignment iff the circuit is true",
      `Quick,
      fun () ->
        List.iter
          (fun c ->
            let cnf, _ = Circuit.tseytin (Vars.with_prefix "x") c 0 in
            List.iter
              (fun f ->
                Alcotest.(check int)
                  "satisfying aux assignments"
                  (if Circuit.eval f c 0 then 1 else 0)
                  (count_satisfying f cnf))
              assignments)
          random_circuits );
    ( "clauses have at most three literals",
      `Quick,
      fun () ->
        List.iter
          (fun c ->
            let cnf, _ = Circuit.tseytin (Vars.with_prefix "x") c 0 in
            List.iter
              (fun cl ->
                Alcotest.(check bool) "width <= 3" true (List.length cl <= 3))
              cnf)
          random_circuits );
    ( "one aux variable per reachable gate",
      `Quick,
      fun () ->
        (* gates 0, 1 and 2 are reachable from 0; gate 3 is not *)
        let c =
          [|
            Circuit.Or (1, 2);
            Circuit.Not 4;
            Circuit.And (4, 5);
            Circuit.Not 5;
            Circuit.Var "a";
            Circuit.Var "b";
          |]
        in
        let cnf, _ = Circuit.tseytin (Vars.with_prefix "x") c 0 in
        Alcotest.(check (list string))
          "variables"
          [ "a"; "b"; "x1"; "x2"; "x3" ]
          (cnf_vars cnf) );
    ( "shared gates are encoded once",
      `Quick,
      fun () ->
        let depth = 200 in
        let cnf, _ =
          Circuit.tseytin (Vars.with_prefix "x") (shared_chain depth) 0
        in
        (* one unit clause for the root, three clauses per And gate *)
        Alcotest.(check int) "clauses" (1 + (3 * depth)) (List.length cnf) );
    ( "a bare variable",
      `Quick,
      fun () ->
        Alcotest.(check bool)
          "cnf" true
          (fst (Circuit.tseytin (Vars.with_prefix "x") [| Circuit.Var "a" |] 0)
          = [ [ Pos "a" ] ]) );
    ( "mapping covers exactly the reachable gates",
      `Quick,
      fun () ->
        List.iter
          (fun c ->
            let _, new_vars = Circuit.tseytin (Vars.with_prefix "x") c 0 in
            let seen = reachable c 0 in
            Array.iteri
              (fun j v ->
                let is_gate =
                  match c.(j) with Circuit.Var _ -> false | _ -> true
                in
                Alcotest.(check bool)
                  (Printf.sprintf "index %d mapped" j)
                  (seen.(j) && is_gate)
                  (Option.is_some v))
              new_vars)
          random_circuits );
    ( "mapped names are exactly the new variables in the CNF",
      `Quick,
      fun () ->
        List.iter
          (fun c ->
            let cnf, new_vars = Circuit.tseytin (Vars.with_prefix "x") c 0 in
            let mapped = Array.to_list new_vars |> List.filter_map Fun.id in
            let aux =
              List.filter (fun v -> not (List.mem v inputs)) (cnf_vars cnf)
            in
            (* [aux] is sorted and deduplicated, so this also checks that the
               mapped names are distinct *)
            Alcotest.(check (list string))
              "names" aux (List.sort compare mapped))
          random_circuits );
    ( "mapped variables take their gates' values",
      `Quick,
      fun () ->
        List.iter
          (fun c ->
            let cnf, new_vars = Circuit.tseytin (Vars.with_prefix "x") c 0 in
            let gate_of_name =
              List.concat
                (List.mapi
                   (fun j v -> Option.to_list (Option.map (fun v -> (v, j)) v))
                   (Array.to_list new_vars))
            in
            List.iter
              (fun f ->
                (* the assignment that sets each new variable to its gate's
                   value, and every input variable according to [f] *)
                let g v =
                  match List.assoc_opt v gate_of_name with
                  | Some j -> Circuit.eval f c j
                  | None -> f v
                in
                let out = Circuit.eval f c 0 in
                Alcotest.(check bool)
                  "CNF = circuit" out (Circuit.eval_cnf g cnf);
                (* every clause except the root's unit clause is a gate
                   constraint, and must hold whatever the output *)
                Alcotest.(check bool)
                  "gate constraints" true
                  (Circuit.eval_cnf g (List.tl cnf)))
              assignments)
          random_circuits );
    ( "mapping from an inner index",
      `Quick,
      fun () ->
        (* 0 comes before the root and 3 is unreachable from it *)
        let c =
          [|
            Circuit.Not 1;
            Circuit.And (2, 4);
            Circuit.Not 4;
            Circuit.Or (4, 5);
            Circuit.Var "a";
            Circuit.Var "b";
          |]
        in
        let _, new_vars = Circuit.tseytin (Vars.with_prefix "x") c 1 in
        Alcotest.(check (array (option string)))
          "mapping"
          [| None; Some "x1"; Some "x2"; None; None; None |]
          new_vars );
    ( "a bare variable maps nothing",
      `Quick,
      fun () ->
        let _, new_vars =
          Circuit.tseytin (Vars.with_prefix "x") [| Circuit.Var "a" |] 0
        in
        Alcotest.(check (array (option string))) "mapping" [| None |] new_vars
    );
    ( "eval_cnf edge cases",
      `Quick,
      fun () ->
        let f v = v = "a" in
        Alcotest.(check bool) "empty CNF" true (Circuit.eval_cnf f []);
        Alcotest.(check bool) "empty clause" false (Circuit.eval_cnf f [ [] ]);
        Alcotest.(check bool)
          "(a | b) & ~b" true
          (Circuit.eval_cnf f [ [ Pos "a"; Pos "b" ]; [ Neg "b" ] ]);
        Alcotest.(check bool)
          "(a | b) & ~a" false
          (Circuit.eval_cnf f [ [ Pos "a"; Pos "b" ]; [ Neg "a" ] ]) );
  ]

(* ------------------------------------------------------------------------ *)
(* Vars                                                                     *)
(* ------------------------------------------------------------------------ *)

let take n (gen : 'v Vars.gen) = List.init n (fun _ -> gen ())

let vars_tests =
  [
    ( "with_prefix counts up from 1",
      `Quick,
      fun () ->
        Alcotest.(check (list string))
          "names" [ "x1"; "x2"; "x3" ]
          (take 3 (Vars.with_prefix "x")) );
    ( "with_prefix ~start",
      `Quick,
      fun () ->
        Alcotest.(check (list string))
          "names" [ "y5"; "y6" ]
          (take 2 (Vars.with_prefix ~start:5 "y")) );
    ( "separate generators are independent",
      `Quick,
      fun () ->
        let g1 = Vars.with_prefix "x" and g2 = Vars.with_prefix "x" in
        (* sequenced explicitly: list elements are evaluated right to left *)
        let n1 = g1 () in
        let n2 = g2 () in
        let n3 = g1 () in
        Alcotest.(check (list string))
          "names" [ "x1"; "x1"; "x2" ] [ n1; n2; n3 ] );
    ( "fresh avoids the constants and never repeats",
      `Quick,
      fun () ->
        let xs = take 100 Vars.fresh in
        Alcotest.(check int)
          "distinct" 100
          (List.length (List.sort_uniq compare xs));
        Alcotest.(check bool)
          "no constants" true
          (List.for_all (fun x -> x <> Vars.false0 && x <> Vars.true0) xs) );
  ]

(* ------------------------------------------------------------------------ *)
(* Deterministic                                                            *)
(* ------------------------------------------------------------------------ *)

module B = Filler.Board_with_cache
module V = Deterministic.Verifier (B)
module P = Deterministic.Minimax (B)

let boards = List.init 10 (fun _ -> B.of_squares (Filler.IO.random_squares ()))
let depths = [ 1; 2; 3; 4 ]

let for_each_board_and_depth fn () =
  List.iter (fun b -> List.iter (fun d -> fn b d) depths) boards

let deterministic_tests =
  [
    ( "honest certificates are accepted",
      `Quick,
      for_each_board_and_depth (fun b max_depth ->
          Alcotest.(check bool)
            "accepted" true
            (V.verify b (P.prove ~max_depth false b))) );
    ( "honest claims are tight",
      `Quick,
      for_each_board_and_depth (fun b max_depth ->
          let claim = P.prove ~max_depth false b in
          if claim.min_tiles < Filler.Constants.total_squares then
            Alcotest.(check bool)
              "min_tiles + 1 rejected" false
              (V.verify b { claim with min_tiles = claim.min_tiles + 1 })) );
    ( "an invalid first move is rejected",
      `Quick,
      for_each_board_and_depth (fun b max_depth ->
          match P.prove ~max_depth false b with
          | { tree = Deterministic.UsMove (_, next); _ } as claim ->
              let bad = B.get_corner b Filler.Board.Us in
              Alcotest.(check bool)
                "rejected" false
                (V.verify b
                   { claim with tree = Deterministic.UsMove (bad, next) })
          | { tree = Deterministic.Done; _ } -> ()) );
    ( "negative min_tiles",
      `Quick,
      fun () ->
        let b = List.hd boards in
        let claim = P.prove ~max_depth:1 false b in
        Alcotest.check_raises "error"
          (Invalid_argument "min_tiles should be >= 0, got -1 instead")
          (fun () -> ignore (V.verify b { claim with min_tiles = -1 })) );
    ( "max_depth must be positive",
      `Quick,
      fun () ->
        Alcotest.check_raises "error"
          (Invalid_argument "Expected max_depth > 0, got 0 instead") (fun () ->
            ignore (P.prove ~max_depth:0 false (List.hd boards))) );
  ]

let () =
  Alcotest.run "Prover"
    [
      ("Circuit.check", check_tests);
      ("Circuit.eval", eval_tests);
      ("Circuit.tseytin", tseytin_tests);
      ("Vars", vars_tests);
      ("Deterministic", deterministic_tests);
    ]
