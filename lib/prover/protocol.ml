module Map = Map.Make (struct
  type t = Program.var

  let compare = compare
end)

module Prover (F : Prime.Field) = struct
  type operator = Fixed of F.t | Exists | Forall | Linearize

  exception Unbound of Program.var

  exception Linearize_exc of Program.var * F.t
  (** A variable is not 0 or 1 but some other value *)

  (** The prover evaluates the multilinear extension of the CNF formula (with
      quantifiers, so either the product for forall or 1-(1-x)(1-y) for exists),
      not treating the large, terminal block of auxiliary variables (exists) in
      any special way (i.e. this follows the normal sumcheck protocol). This
      makes the prover very slow. *)
  let prover_eval prefix (matrix : Program.var Cnf.t) =
    let rec go mapping prefix =
      let insert v x = Map.add v x mapping in
      let get_bound v =
        match Map.find_opt v mapping with
        | Some x -> x
        | None -> raise (Unbound v)
      in
      match prefix with
      | [] -> Cnf.poly_eval (module F) matrix get_bound
      | (Fixed x, v) :: tl -> go (insert v x) tl
      | (Exists, v) :: tl ->
          let f0 = go (insert v F.zero) tl and f1 = go (insert v F.one) tl in
          F.(Infix.(one - ((one - f0) * (one - f1))))
      | (Forall, v) :: tl ->
          let f0 = go (insert v F.zero) tl and f1 = go (insert v F.one) tl in
          F.mul f0 f1
      | (Linearize, v) :: tl ->
          (* Invariant: I can't linearize an unbound variable. *)
          (* For efficiency, only compute f0 and f1 as needed *)
          (* Want to return f0 + x_i * (f1 - f0) *)
          let x_i = get_bound v in
          if F.is_zero x_i then
            let f0 = go (insert v F.zero) tl in
            f0
          else if F.equal x_i F.one then
            let f1 = go (insert v F.one) tl in
            f1
          else raise (Linearize_exc (v, x_i))
    in
    go Map.empty prefix
end
