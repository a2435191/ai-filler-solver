(* Tests for [Prover.Prime].

   - In F_7, every operation is checked exhaustively against integer
     arithmetic mod 7.
   - In F_p for p = 2^127 - 1, field identities are checked on random and
     edge-case elements.
   - The Mersenne exponent table and [prime_gt_two_pow] are checked directly.

   Run with [dune test], or [dune exec test/test_prime.exe] for this file
   alone. *)

open Prover

let () = Random.init 41

(* ------------------------------------------------------------------------ *)
(* F_7, exhaustively                                                        *)
(* ------------------------------------------------------------------------ *)

module F7 = (val Prime.field (Z.of_int 7))

let f7 = Alcotest.testable F7.pp F7.equal
let mod7 n = ((n mod 7) + 7) mod 7
let elements7 = List.init 7 Fun.id

let small_field_tests =
  [
    ( "arithmetic matches integers mod 7",
      `Quick,
      fun () ->
        List.iter
          (fun a ->
            List.iter
              (fun b ->
                let fa = F7.of_int a and fb = F7.of_int b in
                let check name expected actual =
                  Alcotest.check f7
                    (Printf.sprintf "%s %d %d" name a b)
                    (F7.of_int expected) actual
                in
                check "add" (mod7 (a + b)) (F7.add fa fb);
                check "sub" (mod7 (a - b)) (F7.sub fa fb);
                check "mul" (mod7 (a * b)) (F7.mul fa fb);
                if b <> 0 then
                  Alcotest.check f7 "div" fa (F7.mul (F7.div fa fb) fb))
              elements7;
            let fa = F7.of_int a in
            Alcotest.check f7 "neg" (F7.of_int (mod7 (-a))) (F7.neg fa);
            if a <> 0 then
              Alcotest.check f7 "inv" F7.one (F7.mul fa (F7.inv fa));
            (* a^n by repeated multiplication, for n in [0, 8] *)
            let acc = ref F7.one in
            for n = 0 to 8 do
              Alcotest.check f7 (Printf.sprintf "%d^%d" a n) !acc (F7.pow fa n);
              acc := F7.mul !acc fa
            done)
          elements7 );
    ( "of_int and of_z reduce any integer",
      `Quick,
      fun () ->
        List.iter
          (fun n ->
            Alcotest.(check string)
              (string_of_int n)
              (string_of_int (mod7 n))
              (Z.to_string (F7.to_z (F7.of_int n))))
          [ -15; -8; -7; -1; 0; 1; 6; 7; 8; 100; max_int; min_int ] );
    ( "division by zero",
      `Quick,
      fun () ->
        Alcotest.check_raises "inv" Division_by_zero (fun () ->
            ignore (F7.inv F7.zero));
        Alcotest.check_raises "div" Division_by_zero (fun () ->
            ignore (F7.div F7.one F7.zero));
        Alcotest.check_raises "pow" Division_by_zero (fun () ->
            ignore (F7.pow F7.zero (-1))) );
    ( "negative powers are powers of the inverse",
      `Quick,
      fun () ->
        List.iter
          (fun a ->
            let fa = F7.of_int a in
            Alcotest.check f7 "a^-3" (F7.pow (F7.inv fa) 3) (F7.pow fa (-3)))
          [ 1; 2; 3; 4; 5; 6 ] );
    ( "infix operators",
      `Quick,
      fun () ->
        List.iter
          (fun a ->
            List.iter
              (fun b ->
                let fa = F7.of_int a and fb = F7.of_int b in
                Alcotest.check f7 "+" (F7.add fa fb) F7.Infix.(fa + fb);
                Alcotest.check f7 "-" (F7.sub fa fb) F7.Infix.(fa - fb);
                Alcotest.check f7 "*" (F7.mul fa fb) F7.Infix.(fa * fb);
                if b <> 0 then
                  Alcotest.check f7 "/" (F7.div fa fb) F7.Infix.(fa / fb);
                Alcotest.check f7 "~-" (F7.neg fa) F7.Infix.(-fa);
                Alcotest.check f7 "**" (F7.pow fa b) F7.Infix.(fa ** b);
                Alcotest.(check bool) "=" (a = b) F7.Infix.(fa = fb);
                Alcotest.(check bool) "<>" (a <> b) F7.Infix.(fa <> fb))
              elements7)
          elements7 );
    ( "random elements are in range and hit every element",
      `Quick,
      fun () ->
        let seen = Array.make 7 false in
        for _ = 1 to 500 do
          let x = Z.to_int (F7.to_z (F7.random ())) in
          Alcotest.(check bool) "in range" true (0 <= x && x < 7);
          seen.(x) <- true
        done;
        Alcotest.(check bool) "all seen" true (Array.for_all Fun.id seen) );
  ]

(* ------------------------------------------------------------------------ *)
(* A large field                                                            *)
(* ------------------------------------------------------------------------ *)

let big_p = Z.(pred (shift_left one 127))

module F = (val Prime.field big_p)

let f = Alcotest.testable F.pp F.equal

let samples =
  List.map F.of_z
    [
      Z.zero;
      Z.one;
      Z.of_int 2;
      Z.pred big_p;
      Z.(pred (pred big_p));
      Z.shift_left Z.one 64;
      Z.shift_left Z.one 126;
    ]
  @ List.init 50 (fun _ -> F.random ())

let big_field_tests =
  [
    ( "field identities",
      `Quick,
      fun () ->
        List.iter
          (fun a ->
            List.iter
              (fun b ->
                let open F.Infix in
                Alcotest.check f "a + b - b" a (a + b - b);
                Alcotest.check f "a - b + b" a (a - b + b);
                Alcotest.check f "commutative" (a * b) (b * a);
                Alcotest.check f "distributive"
                  ((a + b) * (a - b))
                  ((a * a) - (b * b));
                if not (F.is_zero b) then
                  Alcotest.check f "a / b * b" a (a / b * b))
              samples)
          samples );
    ( "Fermat's little theorem",
      `Quick,
      fun () ->
        List.iter
          (fun a ->
            if not (F.is_zero a) then
              Alcotest.check f "a^(p-1)" F.one (F.powz a (Z.pred big_p)))
          samples );
    ( "representatives are reduced",
      `Quick,
      fun () ->
        List.iter
          (fun a ->
            List.iter
              (fun b ->
                List.iter
                  (fun x ->
                    let x = F.to_z x in
                    Alcotest.(check bool)
                      "in [0, p)" true
                      (Z.geq x Z.zero && Z.lt x big_p))
                  F.[ add a b; sub a b; mul a b; neg a ])
              samples)
          samples;
        Alcotest.(check string)
          "of_int (-1)"
          (Z.to_string (Z.pred big_p))
          (Z.to_string (F.to_z (F.of_int (-1)))) );
  ]

(* ------------------------------------------------------------------------ *)
(* Choosing primes                                                          *)
(* ------------------------------------------------------------------------ *)

let prime_tests =
  [
    ( "field rejects non-primes",
      `Quick,
      fun () ->
        Alcotest.check_raises "15"
          (Invalid_argument "Prime.field: 15 is not prime") (fun () ->
            ignore (Prime.field (Z.of_int 15)));
        Alcotest.check_raises "1" (Invalid_argument "Prime.field: 1 < 2")
          (fun () -> ignore (Prime.field Z.one));
        (* ~check:false skips the primality test, but not the bound *)
        ignore (Prime.field ~check:false (Z.of_int 15)) );
    ( "the small Mersenne exponents give primes",
      `Quick,
      fun () ->
        List.iter
          (fun e ->
            if e <= 607 then
              Alcotest.(check bool)
                (Printf.sprintf "2^%d - 1" e)
                true
                (Z.probab_prime Z.(pred (shift_left one e)) 25 > 0))
          Prime.mersenne_prime_exponents );
    ( "the exponent table is increasing",
      `Quick,
      fun () ->
        let rec increasing = function
          | a :: (b :: _ as rest) -> a < b && increasing rest
          | _ -> true
        in
        Alcotest.(check bool)
          "increasing" true
          (increasing Prime.mersenne_prime_exponents) );
    ( "prime_gt_two_pow",
      `Quick,
      fun () ->
        for x = 0 to 700 do
          let q = Prime.prime_gt_two_pow x in
          Alcotest.(check bool)
            (Printf.sprintf "> 2^%d" x)
            true
            Z.(gt q (shift_left one x));
          (* the smallest Mersenne prime above 2^x: 2^e - 1 for the first
             exponent e > x, since every smaller exponent e' <= x gives
             2^e' - 1 < 2^x *)
          let e = List.find (fun e -> e > x) Prime.mersenne_prime_exponents in
          Alcotest.(check string)
            (Printf.sprintf "minimal for %d" x)
            (Z.to_string Z.(pred (shift_left one e)))
            (Z.to_string q)
        done;
        Alcotest.check_raises "too big"
          (Failure "prime_gt_two_pow: 82589933 too big") (fun () ->
            ignore (Prime.prime_gt_two_pow 82589933)) );
  ]

let () =
  Alcotest.run "Prime"
    [
      ("F_7", small_field_tests);
      ("F_(2^127 - 1)", big_field_tests);
      ("choosing primes", prime_tests);
    ]
