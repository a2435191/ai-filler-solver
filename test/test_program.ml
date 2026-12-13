(* Tests for [Prover.Program], the circuit DSL.

   - Random circuits are built from every gate constructor, reusing earlier
     wires so subcircuits are shared, alongside a reference function computing
     the intended value directly. Builder evaluation, the compiled
     [Circuit.t], and the Tseytin CNF of the compiled circuit must all agree
     with the reference.
   - Simplifications (constant folding, hash-consing, local identities) are
     checked by the gates they create.
   - [Bits] arithmetic is checked exhaustively at small widths.

   Run with [dune test], or [dune exec test/test_program.exe] for this file
   alone. *)

open Prover
module P = Program

let () = Random.init 23
let inputs = [ "a"; "b"; "c"; "d"; "e" ]
let n_inputs = List.length inputs

let index_of v =
  let rec go i = function
    | [] -> invalid_arg ("not an input: " ^ v)
    | h :: t -> if h = v then i else go (i + 1) t
  in
  go 0 inputs

(** All [2^n_inputs] assignments to [inputs] *)
let assignments : (string -> bool) list =
  List.init (1 lsl n_inputs) (fun mask v -> (mask lsr index_of v) land 1 = 1)

(* ------------------------------------------------------------------------ *)
(* Random circuits with a reference semantics                               *)
(* ------------------------------------------------------------------------ *)

type 'v sample = { b : 'v P.t; out : P.wire; reference : ('v -> bool) -> bool }

(** Build [n_ops] random gates over [inputs] and the constants, each operating
    on randomly chosen earlier wires, and return the last one *)
let random_sample n_ops : string sample =
  let b = P.create () in
  let pool =
    ref
      ((P.tt, fun _ -> true)
      :: (P.ff, fun _ -> false)
      :: List.map (fun v -> (P.var b v, fun f -> f v)) inputs)
  in
  let pick () = List.nth !pool (Random.int (List.length !pool)) in
  for _ = 1 to n_ops do
    let (x, fx), (y, fy), (z, fz) = (pick (), pick (), pick ()) in
    let w =
      match Random.int 9 with
      | 0 -> (P.not_ b x, fun f -> not (fx f))
      | 1 -> (P.and_ b x y, fun f -> fx f && fy f)
      | 2 -> (P.or_ b x y, fun f -> fx f || fy f)
      | 3 -> (P.xor b x y, fun f -> fx f <> fy f)
      | 4 -> (P.iff b x y, fun f -> fx f = fy f)
      | 5 -> (P.implies b x y, fun f -> (not (fx f)) || fy f)
      | 6 -> (P.ite b x y z, fun f -> if fx f then fy f else fz f)
      | 7 -> (P.all b [ x; y; z ], fun f -> fx f && fy f && fz f)
      | _ -> (P.any b [ x; y; z ], fun f -> fx f || fy f || fz f)
    in
    pool := w :: !pool
  done;
  let out, reference = List.hd !pool in
  { b; out; reference }

let samples = List.init 200 (fun _ -> random_sample (1 + Random.int 25))

(** Like [Circuit.eval], but [Constant]s evaluate to themselves *)
let eval_compiled f = function
  | P.Constant x -> x
  | P.Circuit c -> Circuit.eval f c 0

(* ------------------------------------------------------------------------ *)
(* Evaluation and compilation                                               *)
(* ------------------------------------------------------------------------ *)

let compile_tests =
  [
    ( "builder evaluation matches the reference",
      `Quick,
      fun () ->
        List.iter
          (fun s ->
            List.iter
              (fun f ->
                Alcotest.(check bool)
                  "eval" (s.reference f) (P.eval s.b f s.out))
              assignments)
          samples );
    ( "compiled circuits match the reference",
      `Quick,
      fun () ->
        List.iter
          (fun s ->
            let compiled = P.compile s.b s.out in
            List.iter
              (fun f ->
                Alcotest.(check bool)
                  "compiled" (s.reference f) (eval_compiled f compiled))
              assignments)
          samples );
    ( "compiled circuits are well formed and contain only reachable gates",
      `Quick,
      fun () ->
        List.iter
          (fun s ->
            match P.compile s.b s.out with
            | P.Constant _ -> ()
            | P.Circuit c ->
                Circuit.check c 0;
                (* every node is reachable from the root: count them by
                   Tseytin, which maps exactly the reachable gates *)
                let _, mapped = Circuit.tseytin (Vars.with_prefix "x") c 0 in
                Array.iteri
                  (fun i m ->
                    match c.(i) with
                    | Circuit.Var _ -> ()
                    | _ ->
                        Alcotest.(check bool)
                          (Printf.sprintf "gate %d reachable" i)
                          true (Option.is_some m))
                  mapped;
                (* and no gate is duplicated *)
                let nodes = Array.to_list c in
                Alcotest.(check int)
                  "distinct gates" (List.length nodes)
                  (List.length (List.sort_uniq compare nodes)))
          samples );
    ( "Tseytin CNF of the compiled circuit matches the reference",
      `Quick,
      fun () ->
        List.iter
          (fun s ->
            match P.compile s.b s.out with
            | P.Constant _ -> ()
            | P.Circuit c ->
                let cnf, mapped = Circuit.tseytin (Vars.with_prefix "x") c 0 in
                let gate_of_name =
                  List.concat
                    (List.mapi
                       (fun j v ->
                         Option.to_list (Option.map (fun v -> (v, j)) v))
                       (Array.to_list mapped))
                in
                List.iter
                  (fun f ->
                    let g v =
                      match List.assoc_opt v gate_of_name with
                      | Some j -> Circuit.eval f c j
                      | None -> f v
                    in
                    Alcotest.(check bool)
                      "cnf" (s.reference f) (Circuit.eval_cnf g cnf))
                  assignments)
          samples );
    ( "constant outputs compile to Constant",
      `Quick,
      fun () ->
        let b = P.create () in
        let a = P.var b "a" in
        let check_const msg expected w =
          match P.compile b w with
          | P.Constant x -> Alcotest.(check bool) msg expected x
          | P.Circuit _ -> Alcotest.fail (msg ^ ": not folded")
        in
        check_const "a || not a" true (P.or_ b a (P.not_ b a));
        check_const "a && not a" false (P.and_ b a (P.not_ b a));
        check_const "xor a a" false (P.xor b a a);
        check_const "iff a a" true (P.iff b a a);
        check_const "empty all" true (P.all b []);
        check_const "empty any" false (P.any b []) );
    ( "compiling an inner wire keeps only its subcircuit",
      `Quick,
      fun () ->
        let b = P.create () in
        let a = P.var b "a" and c = P.var b "c" in
        let inner = P.not_ b a in
        let _outer = P.and_ b inner c in
        match P.compile b inner with
        | P.Circuit compiled ->
            Alcotest.(check bool)
              "circuit" true
              (compiled = [| Circuit.Not 1; Circuit.Var "a" |])
        | P.Constant _ -> Alcotest.fail "unexpected constant" );
    ( "deep circuits compile without recursion",
      `Quick,
      fun () ->
        let b = P.create () in
        let a = P.var b "a" and c = P.var b "c" in
        let depth = 10_000 in
        (* alternating so nothing simplifies: ((a && c) || a) && c ... *)
        let w = ref a in
        for k = 1 to depth do
          w := if k mod 2 = 1 then P.and_ b !w c else P.or_ b !w a
        done;
        match P.compile b !w with
        | P.Circuit compiled ->
            Alcotest.(check int) "size" (depth + 2) (Array.length compiled);
            Alcotest.(check bool) "value" true (P.eval b (fun _ -> true) !w)
        | P.Constant _ -> Alcotest.fail "unexpected constant" );
  ]

(* ------------------------------------------------------------------------ *)
(* Simplifications                                                          *)
(* ------------------------------------------------------------------------ *)

let simplification_tests =
  let wire =
    Alcotest.testable (fun ppf _ -> Format.fprintf ppf "<wire>") ( = )
  in
  [
    ( "identical gates are shared",
      `Quick,
      fun () ->
        let b = P.create () in
        let a = P.var b "a" and c = P.var b "c" in
        let x = P.and_ b a c in
        let n = P.size b in
        Alcotest.check wire "same var" a (P.var b "a");
        Alcotest.check wire "same gate" x (P.and_ b a c);
        Alcotest.check wire "commuted" x (P.and_ b c a);
        Alcotest.(check int) "no new gates" n (P.size b) );
    ( "local identities",
      `Quick,
      fun () ->
        let b = P.create () in
        let a = P.var b "a" and c = P.var b "c" in
        Alcotest.check wire "not not" a (P.not_ b (P.not_ b a));
        Alcotest.check wire "a && a" a (P.and_ b a a);
        Alcotest.check wire "a || a" a (P.or_ b a a);
        Alcotest.check wire "a && true" a (P.and_ b a P.tt);
        Alcotest.check wire "a || false" a (P.or_ b a P.ff);
        Alcotest.check wire "a && false" P.ff (P.and_ b a P.ff);
        Alcotest.check wire "a || true" P.tt (P.or_ b a P.tt);
        Alcotest.check wire "not a && a" P.ff (P.and_ b (P.not_ b a) a);
        Alcotest.check wire "ite true" a (P.ite b P.tt a c);
        Alcotest.check wire "ite false" c (P.ite b P.ff a c);
        Alcotest.check wire "ite same" a (P.ite b c a a);
        Alcotest.check wire "singleton all" a (P.all b [ a ]) );
  ]

(* ------------------------------------------------------------------------ *)
(* Bits                                                                     *)
(* ------------------------------------------------------------------------ *)

(** Bit vectors [x] and [y] of the given widths over fresh variables, and an
    assignment making them equal to [n] and [m] *)
let two_numbers b ~wx ~wy =
  let x = P.Bits.vars b ~width:wx (fun k -> Printf.sprintf "x%d" k) in
  let y = P.Bits.vars b ~width:wy (fun k -> Printf.sprintf "y%d" k) in
  let assign n m v =
    let k = int_of_string (String.sub v 1 (String.length v - 1)) in
    let num = if v.[0] = 'x' then n else m in
    (num lsr k) land 1 = 1
  in
  (x, y, assign)

(** Run [fn n m] for every pair of values of widths [(wx, wy)], for all widths
    up to 3 *)
let for_all_pairs fn =
  for wx = 1 to 3 do
    for wy = 1 to 3 do
      let b = P.create () in
      let x, y, assign = two_numbers b ~wx ~wy in
      for n = 0 to (1 lsl wx) - 1 do
        for m = 0 to (1 lsl wy) - 1 do
          fn b x y (assign n m) n m
        done
      done
    done
  done

let bits_tests =
  [
    ( "of_int",
      `Quick,
      fun () ->
        let b = P.create () in
        for n = 0 to 15 do
          Alcotest.(check int)
            "value" n
            (P.Bits.eval b (fun _ -> assert false) (P.Bits.of_int ~width:4 n))
        done;
        Alcotest.check_raises "too wide"
          (Invalid_argument "16 does not fit in 4 bits") (fun () ->
            ignore (P.Bits.of_int ~width:4 16)) );
    ( "add",
      `Quick,
      fun () ->
        for_all_pairs (fun b x y f n m ->
            Alcotest.(check int)
              "sum" (n + m)
              (P.Bits.eval b f (P.Bits.add b x y))) );
    ( "eq and ge",
      `Quick,
      fun () ->
        for_all_pairs (fun b x y f n m ->
            Alcotest.(check bool) "eq" (n = m) (P.eval b f (P.Bits.eq b x y));
            Alcotest.(check bool) "ge" (n >= m) (P.eval b f (P.Bits.ge b x y)))
    );
    ( "eq_int and ge_int",
      `Quick,
      fun () ->
        for_all_pairs (fun b x _ f n _ ->
            for k = -1 to 9 do
              Alcotest.(check bool)
                (Printf.sprintf "%d = %d" n k)
                (n = k)
                (P.eval b f (P.Bits.eq_int b x k));
              Alcotest.(check bool)
                (Printf.sprintf "%d >= %d" n k)
                (n >= k)
                (P.eval b f (P.Bits.ge_int b x k))
            done) );
    ( "ite",
      `Quick,
      fun () ->
        for_all_pairs (fun b x y f n m ->
            let c = P.var b "c" in
            List.iter
              (fun cv ->
                let g v = if v = "c" then cv else f v in
                Alcotest.(check int)
                  "ite"
                  (if cv then n else m)
                  (P.Bits.eval b g (P.Bits.ite b c x y)))
              [ true; false ]) );
    ( "popcount",
      `Quick,
      fun () ->
        for k = 0 to 7 do
          let b = P.create () in
          let ws = List.init k (fun i -> P.var b (string_of_int i)) in
          let count = P.Bits.popcount b ws in
          for mask = 0 to (1 lsl k) - 1 do
            let f v = (mask lsr int_of_string v) land 1 = 1 in
            let expected =
              List.length
                (List.filter
                   (fun i -> (mask lsr i) land 1 = 1)
                   (List.init k Fun.id))
            in
            Alcotest.(check int) "popcount" expected (P.Bits.eval b f count)
          done
        done );
    ( "popcount of constants folds away",
      `Quick,
      fun () ->
        let b = P.create () in
        let count = P.Bits.popcount b [ P.tt; P.ff; P.tt; P.tt ] in
        Alcotest.(check int)
          "value" 3
          (P.Bits.eval b (fun _ -> assert false) count);
        Alcotest.(check int) "no gates" 0 (P.size b) );
  ]

let () =
  Alcotest.run "Program"
    [
      ("compile", compile_tests);
      ("simplification", simplification_tests);
      ("Bits", bits_tests);
    ]
