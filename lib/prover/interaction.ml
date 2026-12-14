(* Running the protocol: the honest prover from [Setup] against a verifier,
   with the verifier's challenges drawn at random.

   The honest prover's messages are interpolated from their values at
   [0, 1, ..., d] with [Poly.Field.of_sample_points]. The verifier's checks
   are passed in as [verifier]:
   - [verifier.check_initial claim] checks the prover's initial claim;
   - [verifier.check_round] checks round [i]'s message, given the round's
     operator and variable, the degree bound, the current values of the
     variables fixed so far, and the claim the message must be consistent
     with;
   - [verifier.check_final] checks the last claim against the matrix itself
     at the final assignment.

   Each round, after a successful check, the verifier draws a random [c],
   fixes the round's variable to [c] (for a linearization round, replacing its
   previous value), and the next claim is the message evaluated at [c]. *)

(** The verifier's checks, for elements of type ['a] (see [Verifier]) *)
type 'a verifier = {
  check_initial : 'a -> bool;
  check_round :
    op:Protocol.operator ->
    var:Program.var ->
    degree:int ->
    assignment:'a Protocol.Var_map.t ->
    claim:'a ->
    'a list ->
    bool;
  check_final :
    matrix:Program.var Cnf.t ->
    assignment:'a Protocol.Var_map.t ->
    claim:'a ->
    bool;
}

module Make (P : Protocol.P) = struct
  module F = P.F
  module S = Setup.Make (P)
  module Pf = Poly.Field (F)

  type nonrec verifier = F.t verifier

  type outcome =
    | Accepted
    | Rejected_initial  (** The initial claim was rejected *)
    | Rejected_round of int  (** Round [i]'s message was rejected *)
    | Rejected_final  (** The final check failed *)

  type result = {
    outcome : outcome;
    rounds : int;  (** Number of rounds run *)
    field_elements : int;
        (** Field elements sent by the prover, including the initial claim *)
  }

  (** The honest prover's message in round [i]: the coefficients of the
      polynomial through its values at [0, 1, ..., d] *)
  let honest_message inst assignment i =
    S.samples inst assignment i
    |> List.mapi (fun k y -> (F.of_int k, y))
    |> Array.of_list |> Pf.of_sample_points

  (** Run the protocol on [inst]. [message] is the prover's message in each
      round (by default the honest prover's; replace it to test soundness), and
      [initial] its initial claim (by default the honest one). *)
  let run ?initial ?message ~(verifier : verifier) (inst : S.instance) : result
      =
    let message = Option.value message ~default:(honest_message inst) in
    let claim0 =
      match initial with Some c -> c | None -> S.initial_claim inst
    in
    let sent = ref 1 in
    let result outcome rounds = { outcome; rounds; field_elements = !sent } in
    if not (verifier.check_initial claim0) then result Rejected_initial 0
    else
      let rec go i assignment claim =
        if i = S.rounds inst then
          if verifier.check_final ~matrix:inst.matrix ~assignment ~claim then
            result Accepted i
          else result Rejected_final i
        else
          let op, var = inst.ops.(i) in
          let g = message assignment i in
          sent := !sent + List.length g;
          if
            not
              (verifier.check_round ~op ~var ~degree:inst.degrees.(i)
                 ~assignment ~claim g)
          then result (Rejected_round i) (i + 1)
          else
            let c = F.random () in
            go (i + 1) (Protocol.Var_map.add var c assignment) (Pf.eval g c)
      in
      go 0 Protocol.Var_map.empty claim0
end
