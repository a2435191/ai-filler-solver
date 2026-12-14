(* Tests for [Prover.Protocol].

   [prover_eval] is checked on random CNFs over a few move variables, with the
   operator list from the class notes (after each quantifier, linearize every
   variable quantified so far):
   - with nothing fixed, it is the truth value of the QBF, computed by brute
     force;
   - [Linearize] of a variable fixed to a random field element is the line
     through the values at 0 and 1, and of a variable fixed to 0 or 1 is the
     identity;
   - linearizing an unbound variable raises [Unbound].

   Run with [dune test], or [dune exec test/test_protocol.exe] for this file
   alone. *)

open Prover
module F = (val Prime.field Z.(pred (shift_left one 127)))
module P = Protocol.Prover (F)

let () = Random.init 47
let f = Alcotest.testable F.pp F.equal

let vars =
  Program.[ Us_move (0, 0); Opp_move (0, 0); Us_move (1, 0); Opp_move (1, 0) ]

let quantifier = function
  | Program.Opp_move _ -> Protocol.Forall
  | Program.Us_move _ | Program.Aux _ -> Exists

(** The class-notes operator list for [vars]: after each quantifier, linearize
    every variable quantified so far *)
let ops =
  List.concat
    (List.mapi
       (fun i v ->
         (quantifier v, v)
         :: List.map
              (fun u -> (Protocol.Linearize, u))
              (List.filteri (fun j _ -> j <= i) vars))
       vars)

let random_cnf () : Program.var Cnf.t =
  List.init
    (1 + Random.int 6)
    (fun _ ->
      List.init
        (1 + Random.int 3)
        (fun _ ->
          let v = List.nth vars (Random.int (List.length vars)) in
          if Random.bool () then Cnf.Pos v else Cnf.Neg v))

let cnfs = List.init 300 (fun _ -> random_cnf ())

(** The truth value of the QBF with prefix [prefix] (existential for [Us],
    universal for [Opp]) and matrix [cnf], by brute force *)
let rec truth assignment prefix cnf =
  match prefix with
  | [] -> Circuit.eval_cnf (fun v -> List.assoc v assignment) cnf
  | v :: rest -> (
      let a = truth ((v, false) :: assignment) rest cnf
      and b = truth ((v, true) :: assignment) rest cnf in
      match quantifier v with
      | Protocol.Forall -> a && b
      | Protocol.Exists | Protocol.Linearize -> a || b)

(* The operators after the first quantifier and its linearization, so the
   first variable is free in them *)
let x = List.hd vars
let rest = List.tl (List.tl ops)
let eval_at c cnf = P.prover_eval (Protocol.Var_map.singleton x c) rest cnf

let tests =
  [
    ( "with nothing fixed, the value is the QBF's truth value",
      `Quick,
      fun () ->
        List.iter
          (fun cnf ->
            Alcotest.check f "value"
              (F.of_bool (truth [] vars cnf))
              (P.prover_eval Protocol.Var_map.empty ops cnf))
          cnfs );
    ( "Linearize at a random point is the line through 0 and 1",
      `Quick,
      fun () ->
        List.iter
          (fun cnf ->
            let r = F.random () in
            let f0 = eval_at F.zero cnf and f1 = eval_at F.one cnf in
            Alcotest.check f "line"
              F.Infix.(f0 + (r * (f1 - f0)))
              (P.prover_eval
                 (Protocol.Var_map.singleton x r)
                 ((Protocol.Linearize, x) :: rest)
                 cnf))
          cnfs );
    ( "Linearize at 0 or 1 is the identity",
      `Quick,
      fun () ->
        List.iter
          (fun cnf ->
            List.iter
              (fun b ->
                Alcotest.check f "identity" (eval_at b cnf)
                  (P.prover_eval
                     (Protocol.Var_map.singleton x b)
                     ((Protocol.Linearize, x) :: rest)
                     cnf))
              [ F.zero; F.one ])
          cnfs );
    ( "linearizing an unbound variable raises",
      `Quick,
      fun () ->
        Alcotest.check_raises "Unbound" (P.Unbound x) (fun () ->
            ignore
              (P.prover_eval Protocol.Var_map.empty
                 [ (Protocol.Linearize, x) ]
                 [])) );
  ]

let () = Alcotest.run "Protocol" [ ("prover_eval", tests) ]
