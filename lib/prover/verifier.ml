(* The verifier's checks, for [Interaction.run ~verifier:Verifier.Make(F).verifier].

   The prover's messages are polynomials in the round's variable, as lists of
   coefficients ([Pf.t]); evaluate them with [Pf.eval], [Pf.eval_0] and
   [Pf.eval_1]. *)

module Make (F : Prime.Field) = struct
  module I = Interaction.Make (F)
  module Pf = Poly.Field (F)

  (** Check the prover's initial claim, the value of the whole expression *)
  let check_initial (claim : F.t) : bool = F.is_one claim

  (** Check the prover's message [g] in a round with operator [op] on variable
      [var]. [g] should have degree at most [degree]. [claim] is the value the
      expression is supposed to have at the current [assignment]: the values of
      the variables fixed by earlier rounds. For a [Linearize] round, [var]'s
      value in [assignment] is the one it was fixed to before this round. *)
  let check_round ~(op : I.S.P.operator) ~(var : Program.var) ~(degree : int)
      ~(assignment : F.t Protocol.Var_map.t) ~(claim : F.t) (g : Pf.t) : bool =
    assert false

  (** Check the last claim against the arithmetized [matrix] at the final
      [assignment], which fixes every variable *)
  let check_final ~(matrix : Program.var Cnf.t)
      ~(assignment : F.t Protocol.Var_map.t) ~(claim : F.t) : bool =
    assert false

  let verifier : I.verifier = { check_initial; check_round; check_final }
end
