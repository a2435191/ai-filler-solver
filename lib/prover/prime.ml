(* Prime fields F_p on top of Zarith (GMP).

   Since [p] is chosen at run time (e.g. from [prime_gt_two_pow]), a field is a
   first-class module: [let module F = (val field p) in F.Infix.(a + b * c)].
   [Make] is the functor behind it, for when [p] is known statically.

   Cost: calling through a module adds at most an indirect call per operation,
   which is negligible next to the Zarith call (and possible allocation) each
   operation already makes. Building the module is a one-off. *)

(** A finite field with prime characteristic *)
module type Field = sig
  type t
  (** Field elements. Abstract, so plain integers (or elements of a field with a
      different [p]) can't be mixed in by mistake. *)

  val p : Z.t
  (** prime characteristic of the field *)

  val zero : t
  val one : t

  val of_z : Z.t -> t
  (** The element congruent to [n] (which may be negative) *)

  val of_int : int -> t
  (** The element congruent to [n] (which may be negative) *)

  val of_bool : bool -> t
  (** [one] for [true], [zero] for [false] *)

  val to_z : t -> Z.t
  (** The representative in [\[0, p)] *)

  val add : t -> t -> t
  val sub : t -> t -> t
  val mul : t -> t -> t
  val neg : t -> t

  val inv : t -> t
  (** Multiplicative inverse. Raises [Division_by_zero] on [zero]. *)

  val div : t -> t -> t
  (** [div a b] is [a * inv b]. Raises [Division_by_zero] if [b] is [zero]. *)

  val pow : t -> int -> t
  (** [pow a n] is [a^n]. Negative [n] means [(inv a)^(-n)], and raises
      [Division_by_zero] if [a] is [zero]. *)

  val powz : t -> Z.t -> t
  (** Like [pow], with an arbitrary-precision exponent *)

  val equal : t -> t -> bool
  val is_zero : t -> bool
  val is_one : t -> bool

  val random : ?rng:Random.State.t -> unit -> t
  (** A uniformly random element, e.g. for a verifier's challenge. Uses [Random]
      (or [rng]), so it is not cryptographically secure. *)

  val to_string : t -> string
  val pp : Format.formatter -> t -> unit

  (** Operators for use with a local open, e.g. [F.Infix.(a * b + one)]. They
      shadow the integer and float operators of the same names inside the open,
      including [( = )] and [( <> )]. *)
  module Infix : sig
    val ( + ) : t -> t -> t
    val ( - ) : t -> t -> t
    val ( * ) : t -> t -> t
    val ( / ) : t -> t -> t
    val ( ~- ) : t -> t
    val ( ** ) : t -> int -> t
    val ( = ) : t -> t -> bool
    val ( <> ) : t -> t -> bool
  end
end

module Make (P : sig
  val p : Z.t
end) : Field = struct
  type t = Z.t

  let p = P.p
  let zero = Z.zero
  let one = Z.one
  let of_z n = Z.erem n p
  let of_int n = of_z (Z.of_int n)
  let of_bool b = if b then one else zero
  let to_z a = a

  let add a b =
    let s = Z.add a b in
    if Z.geq s p then Z.sub s p else s

  let sub a b =
    let d = Z.sub a b in
    if Z.sign d < 0 then Z.add d p else d

  let mul a b = Z.rem (Z.mul a b) p
  let neg a = if Z.equal a Z.zero then a else Z.sub p a
  let inv a = Z.invert a p
  let div a b = mul a (inv b)
  let powz a n = Z.powm a n p
  let pow a n = powz a (Z.of_int n)
  let equal = Z.equal
  let is_zero a = Z.equal a Z.zero
  let is_one a = Z.equal a Z.one
  let random ?rng () = Z.random_int ?rng p
  let to_string = Z.to_string
  let pp = Z.pp_print

  module Infix = struct
    let ( + ) = add
    let ( - ) = sub
    let ( * ) = mul
    let ( / ) = div
    let ( ~- ) = neg
    let ( ** ) = pow
    let ( = ) = equal
    let ( <> ) a b = not (equal a b)
  end
end

(** The field of integers modulo [p]. Raises [Invalid_argument] if [p] is less
    than 2 or (with [check], the default) if [p] fails a probabilistic primality
    test. Pass [~check:false] for primes known in advance, such as the results
    of [prime_gt_two_pow], where testing a huge [p] would be slow. *)
let field ?(check = true) p : (module Field) =
  if Z.lt p (Z.of_int 2) then
    invalid_arg (Printf.sprintf "Prime.field: %s < 2" (Z.to_string p));
  if check && Z.probab_prime p 25 = 0 then
    invalid_arg (Printf.sprintf "Prime.field: %s is not prime" (Z.to_string p));
  (module Make (struct
    let p = p
  end))

(** OEIS A000043 *)
let mersenne_prime_exponents =
  [
    2; 3; 5; 7; 13; 17; 19; 31; 61; 89; 107; 127; 521; 607; 1279; 2203; 2281;
    3217; 4253; 4423; 9689; 9941; 11213; 19937; 21701; 23209; 44497; 86243;
    110503; 132049; 216091; 756839; 859433; 1257787; 1398269; 2976221; 3021377;
    6972593; 13466917; 20996011; 24036583; 25964951; 30402457; 32582657;
    37156667; 42643801; 43112609; 57885161; 74207281; 77232917; 82589933;
  ]
[@@ocamlformat "break-collection-expressions=wrap"]

(** [prime_gt_two_pow x] returns a prime [> 2^x] *)
let prime_gt_two_pow x =
  match List.find_opt (fun p -> p > x) mersenne_prime_exponents with
  | None -> failwith (Printf.sprintf "prime_gt_two_pow: %d too big" x)
  | Some p ->
      (* p > x, so 2^p > 2^x. But can 2^p - 1 be <= 2^x? It would need to be =. 
         2^p - 1 is a power of 2 only for p = 1, which isn't in the list, 
         so this can't happen.  *)
      (* 2^p - 1 *)
      Z.((one lsl p) - one)
