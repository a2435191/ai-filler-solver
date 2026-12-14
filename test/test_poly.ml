(* Tests for [Poly] and the CNF arithmetization in [Cnf], over [Prime] fields
   passed as first-class modules.

   - [Poly.eval] is compared with the sum of c_i x^i computed term by term,
     and with small hand examples.
   - [add] and [sub] agree with evaluation, and [of_sample_points] recovers a
     polynomial of degree d from its values at d + 1 points (0, ..., d, or
     random distinct points).
   - [Cnf.poly_eval] must agree with [Circuit.eval_cnf] on Boolean inputs, and
     with a hand computation off them.

   Run with [dune test], or [dune exec test/test_poly.exe] for this file
   alone. *)

open Prover

let () = Random.init 43

module F7 = (val Prime.field (Z.of_int 7))
module F = (val Prime.field Z.(pred (shift_left one 127)))
module P = Poly.Field (F)
module P7 = Poly.Field (F7)

let f7 = Alcotest.testable F7.pp F7.equal
let f = Alcotest.testable F.pp F.equal

(* ------------------------------------------------------------------------ *)
(* Poly                                                                     *)
(* ------------------------------------------------------------------------ *)

let poly_tests =
  [
    ( "matches the term-by-term sum",
      `Quick,
      fun () ->
        for _ = 1 to 200 do
          let coeffs = List.init (Random.int 8) (fun _ -> F.random ()) in
          let x = F.random () in
          let expected =
            List.fold_left F.add F.zero
              (List.mapi (fun i c -> F.mul c (F.pow x i)) coeffs)
          in
          Alcotest.check f "eval" expected (P.eval coeffs x)
        done );
    ( "small examples",
      `Quick,
      fun () ->
        let p = List.map F7.of_int and x = F7.of_int in
        let eval = P7.eval in
        Alcotest.check f7 "zero polynomial" F7.zero (eval [] (x 5));
        Alcotest.check f7 "constant" (x 3) (eval (p [ 3 ]) (x 5));
        (* (x - 1)(x - 2) = x^2 - 3x + 2 *)
        let g = p [ 2; -3; 1 ] in
        Alcotest.check f7 "root 1" F7.zero (eval g (x 1));
        Alcotest.check f7 "root 2" F7.zero (eval g (x 2));
        Alcotest.check f7 "at 0" (x 2) (eval g (x 0));
        (* 1 + 3 + 2 = 6 *)
        Alcotest.check f7 "at -1" (x 6) (eval g (x (-1)));
        (* x^6 = 1 for x <> 0 in F_7 *)
        Alcotest.check f7 "x^6" F7.one (eval (p [ 0; 0; 0; 0; 0; 0; 1 ]) (x 3))
    );
  ]

(* ------------------------------------------------------------------------ *)
(* Arithmetic and interpolation                                             *)
(* ------------------------------------------------------------------------ *)

let random_poly degree = List.init (degree + 1) (fun _ -> F.random ())

(** [p] with trailing zero coefficients removed, so that polynomials of
    different representations can be compared *)
let normalize p =
  let rec drop = function z :: rest when F.is_zero z -> drop rest | l -> l in
  List.rev (drop (List.rev p))

let poly = Alcotest.(list f)

(** Sample [p] at [xs] *)
let sample p xs = Array.map (fun x -> (x, P.eval p x)) xs

let integers d = Array.init (d + 1) F.of_int

(** [d + 1] distinct random elements *)
let random_points d =
  let rec go acc =
    if List.length acc = d + 1 then Array.of_list acc
    else
      let x = F.random () in
      go (if List.exists (F.equal x) acc then acc else x :: acc)
  in
  go []

let interpolation_tests =
  [
    ( "add and sub agree with evaluation",
      `Quick,
      fun () ->
        for _ = 1 to 100 do
          let p = random_poly (Random.int 6)
          and q = random_poly (Random.int 6) in
          let x = F.random () in
          let ev g = P.eval g x in
          Alcotest.check f "add" (F.add (ev p) (ev q)) (ev (P.add p q));
          Alcotest.check f "sub" (F.sub (ev p) (ev q)) (ev (P.sub p q))
        done );
    ( "recovers coefficients from the values at 0, ..., d",
      `Quick,
      fun () ->
        for d = 0 to 8 do
          for _ = 1 to 10 do
            let p = random_poly d in
            Alcotest.check poly
              (Printf.sprintf "degree %d" d)
              p
              (P.of_sample_points (sample p (integers d)))
          done
        done );
    ( "recovers coefficients from arbitrary distinct points",
      `Quick,
      fun () ->
        for d = 0 to 8 do
          for _ = 1 to 10 do
            let p = random_poly d in
            Alcotest.check poly
              (Printf.sprintf "degree %d" d)
              p
              (P.of_sample_points (sample p (random_points d)))
          done
        done );
    ( "passes through the points",
      `Quick,
      fun () ->
        for d = 0 to 8 do
          let points =
            Array.map (fun x -> (x, F.random ())) (random_points d)
          in
          let p = P.of_sample_points points in
          Array.iter
            (fun (x, y) ->
              Alcotest.check f (Printf.sprintf "degree %d" d) y (P.eval p x))
            points
        done );
    ( "lower-degree polynomials have zero leading coefficients",
      `Quick,
      fun () ->
        (* a line sampled at 5 points *)
        let p = random_poly 1 in
        Alcotest.check poly "line" (normalize p)
          (normalize (P.of_sample_points (sample p (integers 4)))) );
    ( "small examples in F_7",
      `Quick,
      fun () ->
        let pts l =
          Array.of_list (List.map (fun (x, y) -> (F7.of_int x, F7.of_int y)) l)
        in
        let check name expected points =
          Alcotest.(check (list f7))
            name
            (List.map F7.of_int expected)
            (P7.of_sample_points (pts points))
        in
        check "constant" [ 3 ] [ (0, 3) ];
        (* 2 + 3x *)
        check "line" [ 2; 3 ] [ (0, 2); (1, 5) ];
        (* x^2 - 3x + 2 = (x - 1)(x - 2) *)
        check "quadratic" [ 2; -3 + 7; 1 ] [ (0, 2); (1, 0); (2, 0) ] );
    ( "no points",
      `Quick,
      fun () ->
        Alcotest.check_raises "empty"
          (Invalid_argument "of_sample_points: no points") (fun () ->
            ignore (P.of_sample_points [||])) );
  ]

(* ------------------------------------------------------------------------ *)
(* CNF arithmetization                                                      *)
(* ------------------------------------------------------------------------ *)

let inputs = [ "a"; "b"; "c"; "d"; "e" ]

let index_of v =
  let rec go i = function
    | [] -> invalid_arg v
    | h :: t -> if h = v then i else go (i + 1) t
  in
  go 0 inputs

let random_cnf () : string Cnf.t =
  List.init (Random.int 7) (fun _ ->
      List.init (Random.int 5) (fun _ ->
          let v = List.nth inputs (Random.int (List.length inputs)) in
          if Random.bool () then Cnf.Pos v else Cnf.Neg v))

let cnf_tests =
  [
    ( "agrees with the formula on Boolean inputs",
      `Quick,
      fun () ->
        for _ = 1 to 200 do
          let cnf = random_cnf () in
          for mask = 0 to (1 lsl List.length inputs) - 1 do
            let b v = (mask lsr index_of v) land 1 = 1 in
            Alcotest.check f "poly_eval"
              (F.of_bool (Circuit.eval_cnf b cnf))
              (Cnf.poly_eval (module F) cnf (fun v -> F.of_bool (b v)))
          done
        done );
    ( "constants",
      `Quick,
      fun () ->
        let x _ = F.random () in
        Alcotest.check f "true" F.one
          (Cnf.poly_eval (module F) Circuit.cnf_true x);
        Alcotest.check f "false" F.zero
          (Cnf.poly_eval (module F) Circuit.cnf_false x) );
    ( "off the Boolean cube",
      `Quick,
      fun () ->
        let x = function
          | "a" -> F.of_int 3
          | "b" -> F.of_int 5
          | _ -> F.of_int 7
        in
        (* clause (a \/ ~b): 1 - (1 - 3)(1 - (1 - 5)) = 1 - (-2)(5) = 11 *)
        Alcotest.check f "clause" (F.of_int 11)
          (Cnf.poly_eval_clause (module F) [ Cnf.Pos "a"; Cnf.Neg "b" ] x);
        (* times clause (c): 1 - (1 - 7) = 7 *)
        Alcotest.check f "cnf" (F.of_int 77)
          (Cnf.poly_eval
             (module F)
             [ [ Cnf.Pos "a"; Cnf.Neg "b" ]; [ Cnf.Pos "c" ] ]
             x);
        (* the same in F_7, where 77 = 0 *)
        let x7 v = F7.of_z (F.to_z (x v)) in
        Alcotest.check f7 "cnf mod 7" F7.zero
          (Cnf.poly_eval
             (module F7)
             [ [ Cnf.Pos "a"; Cnf.Neg "b" ]; [ Cnf.Pos "c" ] ]
             x7) );
  ]

let () =
  Alcotest.run "Poly"
    [
      ("Poly", poly_tests);
      ("interpolation", interpolation_tests);
      ("Cnf", cnf_tests);
    ]
