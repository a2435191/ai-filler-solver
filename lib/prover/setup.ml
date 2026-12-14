(* Setting up the protocol for a Filler instance: the CNF matrix, the operator
   list (quantifiers interleaved with linearizations, as in the class notes),
   the degree of each round's message, and the honest prover's messages as
   sample values.

   Variables are quantified in this order, outermost first: the move bits from
   [Program.quantifier_blocks] ([Us] existential, [Opp] universal), then the
   auxiliary variables from Tseitin, all existential. After each quantifier,
   every variable quantified so far is linearized:

     Q_1 x_1 R_1 Q_2 x_2 R_1 R_2 ... Q_n x_n R_1 ... R_n Phi

   so there are n + n(n + 1)/2 operators, one per round. *)

module Make (F : Prime.Field) = struct
  module P = Protocol.Prover (F)

  type op = Protocol.operator * Program.var

  type instance = {
    matrix : Program.var Cnf.t;  (** The Tseitin CNF of [Program.matrix] *)
    moves : Program.var list;  (** Move bits, outermost first *)
    aux : Program.var list;  (** Tseitin variables *)
    ops : op array;  (** The operators, outermost first; one per round *)
    degrees : int array;
        (** [degrees.(i)] bounds the degree of round [i]'s message in its
            variable. See [degree_bounds]. *)
  }

  (** The operator list for the quantified variables [vars] (outermost first,
      with their quantifiers) *)
  let operators (vars : (Protocol.operator * Program.var) list) : op list =
    List.concat
      (List.mapi
         (fun k q ->
           q
           :: List.map
                (fun (_, v) -> (Protocol.Linearize, v))
                (List.filteri (fun j _ -> j <= k) vars))
         vars)

  (** Number of literals of [v] in [matrix], which bounds the degree of the
      arithmetized matrix in [v] (each literal contributes a factor linear in
      [v]) *)
  let occurrences (matrix : Program.var Cnf.t) =
    let counts = Hashtbl.create 1024 in
    List.iter
      (List.iter (fun (Cnf.Pos v | Cnf.Neg v) ->
           Hashtbl.replace counts v
             (1 + Option.value ~default:0 (Hashtbl.find_opt counts v))))
      matrix;
    fun v -> Option.value ~default:0 (Hashtbl.find_opt counts v)

  (** Degree bounds for each round's message, i.e. for the rest of the
      expression after the round's operator, as a polynomial in that operator's
      variable. With the operator list from [operators]:
      - a quantifier on [x_k] is followed by [R_1 ... R_k]. [R_k] makes the
        expression linear in [x_k], and the other [R]s keep it so: degree 1.
      - an [R] on [x_j] that is followed (further in) by another quantifier
        [Q_(k+1)]: below [Q_(k+1)] the expression is linear in [x_j] (it
        contains [R_j]), [Q_(k+1)] multiplies two such expressions, and the [R]s
        on other variables in between keep the degree: degree 2.
      - an [R] on [x_j] in the last block, [R_j ... R_n Phi]: the [R]s on other
        variables keep the degree of [Phi] in [x_j], at most the number of
        literals of [x_j]. *)
  let degree_bounds matrix (ops : op array) =
    let occurrences = occurrences matrix in
    let n = Array.length ops in
    (* quantifier_after.(i): some quantifier comes after position i *)
    let quantifier_after = Array.make (n + 1) false in
    for i = n - 1 downto 0 do
      quantifier_after.(i) <-
        (quantifier_after.(i + 1)
        || match fst ops.(i) with Protocol.Linearize -> false | _ -> true)
    done;
    Array.mapi
      (fun i (op, v) ->
        match op with
        | Protocol.Exists | Forall -> 1
        | Linearize -> if quantifier_after.(i + 1) then 2 else occurrences v)
      ops

  (** The instance for "[Us] can capture at least [threshold] squares in [depth]
      plies" (see [Program.matrix]) *)
  let make ~colors ~depth ~threshold (board : int array array) : instance =
    let compiled = Program.compiled ~colors ~depth ~threshold board in
    let matrix, mapping = Dsl.cnf_of_compiled (Program.aux_gen ()) compiled in
    let blocks = Program.quantifier_blocks ~colors ~depth in
    let quantifier = function
      | Filler.Board.Us -> Protocol.Exists
      | Filler.Board.Opp -> Forall
    in
    let moves = List.concat_map snd blocks in
    let aux = Array.to_list mapping |> List.filter_map Fun.id in
    let vars =
      List.concat_map
        (fun (player, vs) -> List.map (fun v -> (quantifier player, v)) vs)
        blocks
      @ List.map (fun v -> (Protocol.Exists, v)) aux
    in
    let ops = Array.of_list (operators vars) in
    { matrix; moves; aux; ops; degrees = degree_bounds matrix ops }

  let rounds inst = Array.length inst.ops

  (** The operators after round [i] *)
  let suffix inst i =
    Array.to_list (Array.sub inst.ops (i + 1) (rounds inst - i - 1))

  (** The honest prover's initial claim: the value of the whole expression,
      which is 1 if the formula is true and 0 otherwise *)
  let initial_claim inst =
    P.prover_eval Protocol.Var_map.empty (Array.to_list inst.ops) inst.matrix

  (** The honest prover's message in round [i], as its values at
      [0, 1, ..., degrees.(i)]: the rest of the expression after round [i]'s
      operator, with that operator's variable set to each sample point and every
      other variable as in [assignment] (the values fixed by earlier rounds) *)
  let samples inst (assignment : F.t Protocol.Var_map.t) i : F.t list =
    let _, v = inst.ops.(i) in
    let rest = suffix inst i in
    List.init
      (inst.degrees.(i) + 1)
      (fun k ->
        P.prover_eval
          (Protocol.Var_map.add v (F.of_int k) assignment)
          rest inst.matrix)
end
