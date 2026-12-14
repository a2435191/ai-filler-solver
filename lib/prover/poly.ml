(* Univariate polynomials over a prime field, represented as a list of
   coefficients. Functions take the field as a first-class module, e.g.
   [Poly.eval (module F) f x] after [let module F = (val Prime.field p)]. *)

type 'a t = 'a list
(** Polynomial coefficients. Starts with the x^0 (constant) coefficient if not
    empty. *)

(** Evaluate [f] at [x]. See [Cnf.poly_eval] for a version that does this for
    the polynomial extension from a CNF, without actually computing the
    coefficients of the CNF. *)
let eval (type a) (module F : Prime.Field with type t = a) (f : a t) (x : a) : a
    =
  let rec go acc = function
    | [] -> acc
    | c0 :: rest -> go F.(add c0 (mul x acc)) rest
  in
  go F.zero (List.rev f)

(** Like [eval F f 0] *)
let eval_0 (type a) (module F : Prime.Field with type t = a) : a t -> a =
  function
  | [] -> F.zero
  | c0 :: _ -> c0

(** Like [eval F f 1] *)
let eval_1 (type a) (module F : Prime.Field with type t = a) : a t -> a =
  List.fold_left F.add F.zero

let add (module F : Prime.Field) (p1 : F.t t) (p2 : F.t t) : F.t t =
  let rec go = function
    | l, [] -> l
    | [], r -> r
    | x :: t, y :: s -> F.add x y :: go (t, s)
  in
  go (p1, p2)

let sub (module F : Prime.Field) p1 p2 = add (module F) p1 (List.map F.neg p2)

(** If we know (0, y_0), (1, y_1), ..., (d, y_d) are in the graph of x |-> a_0 +
    a_1 x + ... + a_d x^d, then the first pair tells us that a_0 = y_0. Then y_0
    \+ 1 (a_1 + a_2 1 + ... + a_d 1^(d-1)) = y_1 *)
let of_sample_points (module F : Prime.Field) (points : (F.t * F.t) array) :
    F.t t =
  (* Neville's algorithm https://en.wikipedia.org/wiki/Neville%27s_algorithm *)
  (* But instead of wanting to interpolate, we want the polynomial coefficients *)
  let len = Array.length points in
  if len = 0 then invalid_arg "of_sample_points: no points";
  let n = len - 1 in
  let cache = Array.make_matrix (n + 1) (n + 1) None in
  (* elements are in increasing degree order (as usual) *)
  let rec go d i =
    assert (0 <= d && d <= n);
    assert (0 <= i && i <= n - d);
    match cache.(d).(i) with
    | Some res -> res
    | None ->
        let res =
          if d = 0 then [ snd points.(i) ]
          else
            (* u(x), v(x) *)
            let u = go (d - 1) (i + 1) in
            assert (List.length u = d);
            let v = go (d - 1) i in
            assert (List.length v = d);
            (* Both have coefficients for a degree-(d-1) polynomial *)
            let x_i = fst points.(i) and x_i_add_d = fst points.(i + d) in
            let denominator = F.sub x_i x_i_add_d in
            assert (not (F.is_zero denominator));
            (* (x - x_i) * u(x) (applied elementwise) *)
            (* x * u(x) *)
            let l = sub (module F) (F.zero :: u) (List.map (F.mul x_i) u)
            and r =
              sub (module F) (F.zero :: v) (List.map (F.mul x_i_add_d) v)
            in
            let numerator = sub (module F) l r in
            List.map (fun n -> F.div n denominator) numerator
        in
        cache.(d).(i) <- Some res;
        res
  in
  go n 0
