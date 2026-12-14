(* Tests for [Prover.Setup] and [Prover.Interaction].

   - The operator list has the class-notes shape.
   - The degree bounds are valid: following the honest prover through random
     challenges, each round's message, sampled at d + 2 points, has a zero
     (d + 1)-th finite difference, i.e. degree at most d.
   - On small boards, the initial claim is the truth value of the quantified
     formula, computed by brute force over the moves.
   - [Interaction.run] calls the verifier's checks with the right arguments,
     and stops at the first rejection.

   Run with [dune test], or [dune exec test/test_setup.exe] for this file
   alone. *)

open Prover
module F = (val Prime.field Z.(pred (shift_left one 127)))
module P = Protocol.Naive (F)
module S = Setup.Make (P)
module I = Interaction.Make (P)

let () = Random.init 53
let f = Alcotest.testable F.pp F.equal
let x i = Program.Aux i

(* ------------------------------------------------------------------------ *)
(* Helpers                                                                  *)
(* ------------------------------------------------------------------------ *)

(** [n choose k] in the field *)
let binomial n k =
  let rec go acc i =
    if i > k then acc
    else go F.(div (mul acc (of_int (n - k + i))) (of_int i)) (i + 1)
  in
  go F.one 1

(** The [m]-th finite difference of [values] at 0, which is zero iff the
    polynomial through [values.(0..m)] has degree < [m] *)
let finite_difference values m =
  List.fold_left F.add F.zero
    (List.init (m + 1) (fun k ->
         let term = F.mul (binomial m k) (List.nth values k) in
         if (m - k) mod 2 = 0 then term else F.neg term))

(** Follow the honest prover through random challenges, checking at each round
    that the message has degree at most the bound *)
let check_degrees (inst : S.instance) =
  let assignment = ref Protocol.Var_map.empty in
  Array.iteri
    (fun i (_, v) ->
      let d = inst.degrees.(i) in
      let values =
        List.init (d + 2) (fun k ->
            S.P.eval
              (Protocol.Var_map.add v (F.of_int k) !assignment)
              (S.suffix inst i) inst.matrix)
      in
      Alcotest.check f
        (Printf.sprintf "round %d has degree <= %d" i d)
        F.zero
        (finite_difference values (d + 1));
      assignment := Protocol.Var_map.add v (F.random ()) !assignment)
    inst.ops

(** An instance from a random CNF over [n] variables with random quantifiers *)
let random_instance n : S.instance =
  let vars = List.init n x in
  let matrix =
    List.init
      (1 + Random.int 6)
      (fun _ ->
        List.init
          (1 + Random.int 3)
          (fun _ ->
            let v = List.nth vars (Random.int n) in
            if Random.bool () then Cnf.Pos v else Cnf.Neg v))
  in
  let quantified =
    List.map
      (fun v -> ((if Random.bool () then Protocol.Exists else Forall), v))
      vars
  in
  let ops = Array.of_list (S.operators quantified) in
  { matrix; moves = []; aux = vars; ops; degrees = S.degree_bounds matrix ops }

(** Small boards and parameters, for which the naive prover is fast enough *)
let small_instances =
  [
    ([| [| 0; 1 |] |], 3, 1, 1);
    ([| [| 0; 2; 1 |] |], 3, 1, 2);
    ([| [| 0; 2; 1 |] |], 3, 1, 3);
    ([| [| 0; 1 |]; [| 2; 1 |] |], 3, 1, 2);
    ([| [| 0; 2 |]; [| 2; 1 |] |], 3, 1, 3);
  ]

(* ------------------------------------------------------------------------ *)
(* Tests                                                                    *)
(* ------------------------------------------------------------------------ *)

let setup_tests =
  [
    ( "operator list shape",
      `Quick,
      fun () ->
        let ops =
          S.operators [ (Protocol.Exists, x 0); (Forall, x 1); (Exists, x 2) ]
        in
        Alcotest.(check bool)
          "ops" true
          (ops
          = Protocol.
              [
                (Exists, x 0);
                (Linearize, x 0);
                (Forall, x 1);
                (Linearize, x 0);
                (Linearize, x 1);
                (Exists, x 2);
                (Linearize, x 0);
                (Linearize, x 1);
                (Linearize, x 2);
              ]) );
    ( "degree bounds hold on random CNFs",
      `Quick,
      fun () ->
        for _ = 1 to 40 do
          check_degrees (random_instance 4)
        done );
    ( "degree bounds hold on Filler instances",
      `Slow,
      fun () ->
        List.iter
          (fun (board, colors, depth, threshold) ->
            check_degrees (S.make ~colors ~depth ~threshold board))
          [ ([| [| 0; 1 |] |], 3, 1, 1) ] );
    ( "instances: one round per operator, moves and aux disjoint",
      `Quick,
      fun () ->
        List.iter
          (fun (board, colors, depth, threshold) ->
            let inst = S.make ~colors ~depth ~threshold board in
            let n = List.length inst.moves + List.length inst.aux in
            Alcotest.(check int)
              "rounds"
              (n + (n * (n + 1) / 2))
              (S.rounds inst);
            Alcotest.(check bool)
              "disjoint" true
              (List.for_all (fun v -> not (List.mem v inst.aux)) inst.moves))
          small_instances );
    ( "the initial claim is the formula's truth value",
      `Quick,
      fun () ->
        List.iter
          (fun (board, colors, depth, threshold) ->
            let inst = S.make ~colors ~depth ~threshold board in
            (* brute force over the moves, evaluating the matrix circuit *)
            let b = Dsl.create () in
            let out = Program.matrix b ~colors ~depth ~threshold board in
            let width = Program.color_width colors in
            let codes = List.init (1 lsl width) Fun.id in
            let moves = Array.make depth 0 in
            let assignment = function
              | Program.Us_move (k, i) -> (moves.(2 * k) lsr i) land 1 = 1
              | Program.Opp_move (k, i) ->
                  (moves.((2 * k) + 1) lsr i) land 1 = 1
              | Program.Aux _ -> assert false
            in
            let rec truth p =
              if p = depth then Dsl.eval b assignment out
              else
                let value k =
                  moves.(p) <- k;
                  truth (p + 1)
                in
                match Program.mover p with
                | Filler.Board.Us -> List.exists value codes
                | Filler.Board.Opp -> List.for_all value codes
            in
            Alcotest.check f
              (Printf.sprintf "threshold %d" threshold)
              (F.of_bool (truth 0))
              (S.initial_claim inst))
          small_instances );
  ]

(** A verifier that records what it was asked and accepts everything *)
let recording_verifier log : I.verifier =
  {
    Interaction.check_initial = (fun _ -> true);
    check_round =
      (fun ~op:_ ~var ~degree ~assignment:_ ~claim:_ g ->
        log := (var, degree, List.length g) :: !log;
        true);
    check_final = (fun ~matrix:_ ~assignment:_ ~claim:_ -> true);
  }

let interaction_tests =
  [
    ( "run passes each round's variable, degree and message",
      `Quick,
      fun () ->
        let inst = random_instance 3 in
        let log = ref [] in
        let r = I.run ~verifier:(recording_verifier log) inst in
        Alcotest.(check bool) "accepted" true (r.outcome = I.Accepted);
        Alcotest.(check int) "rounds" (S.rounds inst) r.rounds;
        Alcotest.(check bool)
          "log" true
          (List.rev !log
          = Array.to_list
              (Array.mapi
                 (fun i (_, v) -> (v, inst.degrees.(i), inst.degrees.(i) + 1))
                 inst.ops));
        Alcotest.(check int)
          "field elements"
          (1 + Array.fold_left (fun n d -> n + d + 1) 0 inst.degrees)
          r.field_elements );
    ( "run stops at the first rejection",
      `Quick,
      fun () ->
        let inst = random_instance 3 in
        let calls = ref 0 in
        let verifier =
          {
            (recording_verifier (ref [])) with
            check_round =
              (fun ~op:_ ~var:_ ~degree:_ ~assignment:_ ~claim:_ _ ->
                incr calls;
                !calls < 3);
          }
        in
        let r = I.run ~verifier inst in
        Alcotest.(check bool)
          "rejected at round 2" true
          (r.outcome = I.Rejected_round 2);
        Alcotest.(check int) "check_round calls" 3 !calls;
        let r =
          I.run
            ~verifier:
              {
                (recording_verifier (ref [])) with
                check_initial = (fun _ -> false);
              }
            inst
        in
        Alcotest.(check bool)
          "rejected initially" true
          (r.outcome = I.Rejected_initial) );
  ]

let () =
  Alcotest.run "Setup"
    [ ("Setup", setup_tests); ("Interaction", interaction_tests) ]
