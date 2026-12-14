(* Cheating provers, for testing the protocol's soundness.

   - [false_claim]: claim the formula is true (initial claim 1) but otherwise
     send the honest messages. The first round's check catches this.
   - [tamper ~round]: honest, except that one coefficient of one round's
     message is changed. That round's check catches this.
   - [liar]: claim 1, and in every round send the honest polynomial patched so
     that it passes that round's check against the current (false) claim. Only
     the final check can catch this, and it fails to with probability at most
     the sum over rounds of degree / p (Schwartz-Zippel), which is noticeable
     for small primes.
   - [liar_from ~round]: honest (and truthful) until [round], where it sends a
     wrong polynomial that still passes that round's check (the honest one
     plus a multiple of x(x - 1), which vanishes at 0 and 1), then patches like
     [liar]. This makes the claims false partway through, on an instance whose
     matrix is not constant. *)

module Make (P : Protocol.P) = struct
  module F = P.F
  module I = Interaction.Make (P)
  module S = I.S
  module Pf = Poly.Field (F)

  type prover = {
    initial : F.t;
    message : F.t Protocol.Var_map.t -> int -> Pf.t;
  }

  let honest inst =
    { initial = S.initial_claim inst; message = I.honest_message inst }

  let false_claim inst = { (honest inst) with initial = F.one }

  (** Honest, but add 1 to the constant coefficient of round [round]'s message
  *)
  let tamper inst ~round =
    let h = honest inst in
    {
      h with
      message =
        (fun assignment i ->
          let g = h.message assignment i in
          if i <> round then g
          else
            match g with
            | c0 :: rest -> F.add c0 F.one :: rest
            | [] -> [ F.one ]);
    }

  (** [g] changed as little as possible so that it passes the check for [op]
      against [claim], where [a] is the linearized variable's current value (for
      [Linearize]). Changes [g(0)] by adding a multiple of [1 - x], or if that
      can't work, [g(1)] by adding a multiple of [x]; for a constant message
      ([degree = 0]) replaces it outright. Returns [g] unchanged if no such
      change exists. *)
  let patch ~op ~degree ~a ~claim (g : Pf.t) : Pf.t =
    let open F.Infix in
    let g0 = Pf.eval_0 g and g1 = Pf.eval_1 g in
    let shift0 d = Pf.add g [ d; F.neg d ] (* changes g(0) by d *)
    and shift1 d =
      Pf.add g [ F.zero; d ]
      (* changes g(1) by d *)
    in
    let nonzero x = not (F.is_zero x) in
    if Int.equal degree 0 then
      (* g is a constant v, with g(0) = g(1) = v *)
      match op with
      | Protocol.Linearize -> [ claim ]
      | Forall | Exists -> g
    else
      match op with
      | Protocol.Exists ->
          (* 1 - (1 - g0)(1 - g1) = claim *)
          if nonzero (F.one - g1) then
            shift0 (F.one - ((F.one - claim) / (F.one - g1)) - g0)
          else if nonzero (F.one - g0) then
            shift1 (F.one - ((F.one - claim) / (F.one - g0)) - g1)
          else g
      | Forall ->
          (* g0 g1 = claim *)
          if nonzero g1 then shift0 ((claim / g1) - g0)
          else if nonzero g0 then shift1 ((claim / g0) - g1)
          else g
      | Linearize ->
          (* (1 - a) g0 + a g1 = claim *)
          if nonzero (F.one - a) then
            shift0 (((claim - (a * g1)) / (F.one - a)) - g0)
          else shift1 (claim - g1)

  (** The adaptive liar described above. It tracks the current claim itself: the
      previous message evaluated at the challenge the verifier fixed. *)
  let liar (inst : S.instance) =
    let previous = ref None in
    let claim assignment =
      match !previous with
      | None -> F.one
      | Some (g, var) -> Pf.eval g (Protocol.Var_map.find var assignment)
    in
    {
      initial = F.one;
      message =
        (fun assignment i ->
          let op, var = inst.ops.(i) in
          let a =
            match Protocol.Var_map.find_opt var assignment with
            | Some a -> a
            | None -> F.zero
          in
          let g =
            patch ~op ~degree:inst.degrees.(i) ~a ~claim:(claim assignment)
              (I.honest_message inst assignment i)
          in
          previous := Some (g, var);
          g);
    }

  (** Like [liar], but starts lying at [round], which must allow degree at least
      2 *)
  let liar_from (inst : S.instance) ~round =
    if inst.degrees.(round) < 2 then
      invalid_arg "liar_from: the round must allow degree at least 2";
    let previous = ref None in
    {
      initial = S.initial_claim inst;
      message =
        (fun assignment i ->
          let op, var = inst.ops.(i) in
          let honest = I.honest_message inst assignment i in
          let g =
            if i < round then honest
            else if i = round then
              (* + d x (x - 1), for a random nonzero d *)
              let d =
                let rec go () =
                  let d = F.random () in
                  if F.is_zero d then go () else d
                in
                go ()
              in
              Pf.add honest [ F.zero; F.neg d; d ]
            else
              let claim =
                match !previous with
                | None -> assert false
                | Some (g, v) -> Pf.eval g (Protocol.Var_map.find v assignment)
              in
              let a =
                Option.value ~default:F.zero
                  (Protocol.Var_map.find_opt var assignment)
              in
              patch ~op ~degree:inst.degrees.(i) ~a ~claim honest
          in
          previous := Some (g, var);
          g);
    }

  let run (p : prover) ~verifier inst =
    I.run ~initial:p.initial ~message:p.message ~verifier inst

  (** The Schwartz-Zippel bound on a cheating prover's success probability: the
      sum over rounds of degree / p *)
  let soundness_bound (inst : S.instance) =
    Q.div (Q.of_int (Array.fold_left ( + ) 0 inst.degrees)) (Q.of_bigint F.p)
end
