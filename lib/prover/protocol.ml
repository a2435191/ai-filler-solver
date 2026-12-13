exception Unbound of Program.var

(** The prover evaluates the multilinear extension of the CNF formula (with
    quantifiers, so either the product for forall or 1-(1-x)(1-y) for exists),
    not treating the large, terminal block of auxiliary variables (exists) in
    any special way (i.e. this follows the normal sumcheck protocol). This makes
    the prover very slow.

    TODO actually do the multilinear extension stuff

    [prover_eval F fixed prefix matrix] fixes some number of variables rather
    than evaluating their product or 1-(1-x)(1-y) over \{0, 1\}. These are the
    variables [v] for which [fixed v] is [Some _]. *)
let prover_eval (module F : Prime.Field) (fixed : F.t list)
    (prefix : Program.var list) (matrix : Program.var Cnf.t) : F.t =
  let fixed_len = List.length fixed in
  let fixed_mapping_assoc = List.(combine (take fixed_len prefix) fixed) in
  let fixed_mapping v = List.assoc_opt v fixed_mapping_assoc in
  let rec go mapping prefix =
    match prefix with
    | [] ->
        Cnf.poly_eval
          (module F)
          matrix
          (fun v ->
            match mapping v with Some x -> x | None -> raise (Unbound v))
    | v :: tl ->
        let add_to_mapping x =
         fun v' -> if v' = v then Some x else mapping v'
        in
        let val_0 = go (add_to_mapping F.zero) tl in
        let val_1 = go (add_to_mapping F.one) tl in
        begin match v with
        | Program.Opp_move _ ->
            (* forall *)
            F.mul val_0 val_1
        | Us_move _ | Aux _ ->
            (* exists *)
            F.Infix.(F.one - ((F.one - val_0) * (F.one - val_1)))
        end
  in
  go fixed_mapping (List.drop fixed_len prefix)
(* 

  in
  go (Fun.const None) prefix *)
(* let n_fixed = List.length fixed in
  let rev_fixed = List.rev fixed in *)
