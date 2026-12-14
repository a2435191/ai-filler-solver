(** Maps from variables to their values *)
module Var_map = Map.Make (struct
  type t = Program.var

  let compare = compare
end)

(** An operator applied to the arithmetized matrix. [Exists] and [Forall]
    quantify their variable over [{0, 1}], as [1 - (1 - f0)(1 - f1)] and
    [f0 * f1] respectively; [Linearize] is the linearization (degree reduction)
    operator [R], [(1 - x) f0 + x f1], for a variable [x] that is already bound.
*)
type operator = Exists | Forall | Linearize

exception Unbound of Program.var
(** A variable of the matrix, or one being linearized, has no value *)

(** A prover: a way to evaluate the operators applied to the arithmetized
    matrix, which is all the honest prover needs (see [Setup.samples]) *)
module type P = sig
  module F : Prime.Field

  val eval :
    F.t Var_map.t -> (operator * Program.var) list -> Program.var Cnf.t -> F.t
  (** [eval assignment ops matrix] evaluates [O_1 ... O_k Phi] at [assignment],
      where [ops] is [O_1, ..., O_k] (outermost first) and [Phi] is the
      arithmetization of [matrix]. [assignment] gives the current values of the
      variables bound by earlier rounds of the protocol; every other variable
      must be quantified in [ops]. Raises [Unbound] otherwise. *)
end

(** The naive prover *)
module Naive (F : Prime.Field) : P with module F = F = struct
  module F = F

  (** [eval assignment ops matrix] evaluates [O_1 ... O_k Phi] at [assignment],
      where [ops] is [O_1, ..., O_k] (outermost first) and [Phi] is the
      arithmetization of [matrix]. [assignment] gives the current values of the
      variables bound by earlier rounds of the protocol; every other variable
      must be quantified in [ops].

      This is the naive prover: it does not treat the large, innermost block of
      auxiliary (exists) variables specially, so it takes time exponential in
      the number of variables. [Linearize] of a variable whose value is 0 or 1
      is the identity, so it is evaluated without branching. *)
  let eval (assignment : F.t Var_map.t) (ops : (operator * Program.var) list)
      (matrix : Program.var Cnf.t) : F.t =
    let rec go assignment ops =
      let with_value v x = Var_map.add v x assignment in
      let value v =
        match Var_map.find_opt v assignment with
        | Some x -> x
        | None -> raise (Unbound v)
      in
      match ops with
      | [] -> Cnf.poly_eval (module F) matrix value
      | (Exists, v) :: rest ->
          let f0 = go (with_value v F.zero) rest
          and f1 = go (with_value v F.one) rest in
          F.(Infix.(one - ((one - f0) * (one - f1))))
      | (Forall, v) :: rest ->
          let f0 = go (with_value v F.zero) rest
          and f1 = go (with_value v F.one) rest in
          F.mul f0 f1
      | (Linearize, v) :: rest ->
          let x_i = value v in
          (* if x_i = 0, then R_(x_i) f(x) = f(x), and ditto for x_i = 1  *)
          if F.is_zero x_i || F.is_one x_i then go assignment rest
          else
            let f0 = go (with_value v F.zero) rest
            and f1 = go (with_value v F.one) rest in
            F.(Infix.(f0 + (x_i * (f1 - f0))))
    in
    go assignment ops
end

(** The faster prover. TODO: treat the innermost block of auxiliary variables
    specially. *)
module Fast (F : Prime.Field) : P with module F = F = struct
  module F = F

  let eval (assignment : F.t Var_map.t) (ops : (operator * Program.var) list)
      (matrix : Program.var Cnf.t) : F.t =
    let rec go assignment ops =
      let with_value v x = Var_map.add v x assignment in
      let value v =
        match Var_map.find_opt v assignment with
        | Some x -> x
        | None -> raise (Unbound v)
      in
      match ops with
      | [] -> Cnf.poly_eval (module F) matrix value
      | (Exists, Program.Aux v) :: rest -> assert false (* TODO *)
      | (Exists, v) :: rest ->
          let f0 = go (with_value v F.zero) rest
          and f1 = go (with_value v F.one) rest in
          F.(Infix.(one - ((one - f0) * (one - f1))))
      | (Forall, v) :: rest ->
          let f0 = go (with_value v F.zero) rest
          and f1 = go (with_value v F.one) rest in
          F.mul f0 f1
      | (Linearize, v) :: rest ->
          let x_i = value v in
          (* if x_i = 0, then R_(x_i) f(x) = f(x), and ditto for x_i = 1  *)
          if F.is_zero x_i || F.is_one x_i then go assignment rest
          else
            let f0 = go (with_value v F.zero) rest
            and f1 = go (with_value v F.one) rest in
            F.(Infix.(f0 + (x_i * (f1 - f0))))
    in
    go assignment ops
end
