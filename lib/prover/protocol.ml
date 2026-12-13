exception Unbound of Program.var

module Map = Map.Make (struct
  type t = Program.var

  let compare = compare
end)

module Prover (F : Prime.Field) = struct
  type operator = Fixed of F.t | Exists | Forall | Linearize

  (** The prover evaluates the multilinear extension of the CNF formula (with
      quantifiers, so either the product for forall or 1-(1-x)(1-y) for exists),
      not treating the large, terminal block of auxiliary variables (exists) in
      any special way (i.e. this follows the normal sumcheck protocol). This
      makes the prover very slow. *)
  let prover_eval (prefix : (operator * Program.var) list)
      (matrix : Program.var Cnf.t) : F.t =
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
      | (op, v) :: tl -> begin
          let f0 = go (insert v F.zero) tl and f1 = go (insert v F.one) tl in
          match op with
          | Exists -> F.(Infix.(one - ((one - f0) * (one - f1))))
          | Forall -> F.mul f0 f1
          | Linearize ->
              (* Invariant: I can't linearize an unbound variable. *)
              let x_i = get_bound v in
              F.(Infix.(f0 + (x_i * (f1 - f0))))
          | Fixed _ -> assert false
        end
    in
    go Map.empty prefix
end
