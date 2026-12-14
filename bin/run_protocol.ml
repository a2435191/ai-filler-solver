(* Run the interactive proof for Filler end to end, and the soundness
   experiments.

     dune exec bin/run_protocol.exe -- [options]

   For each board (fixed small examples, or random ones with --random), with
   [s] set to the best score Us can guarantee in [depth] plies (by minimax) and
   to one more than that:
   - the honest prover runs against the verifier. It should be accepted
     exactly when the claim is true; the time each side takes is reported.
   - with --cheat, cheating provers run on the false claim (s = best + 1):
     a false initial claim with honest messages, and an adaptive liar that
     passes every round's check, so only the final check can catch it. With a small prime (--prime), the liar sometimes gets through, and
     its success rate can be compared with the Schwartz-Zippel bound.
   - with --midway N, on the true claim: N provers that change one coefficient
     of one random round's message, and N that are honest until a random
     round and then lie (so the claims become false partway through, with a
     non-constant matrix).

   The naive prover takes time exponential in the number of variables, so
   only very small boards are feasible. *)

open Prover

(* ------------------------------------------------------------------------ *)
(* The game, simulated directly, to find the best guaranteed score          *)
(* ------------------------------------------------------------------------ *)

let region board (y0, x0) =
  let rows = Array.length board and cols = Array.length board.(0) in
  let inside = Array.make_matrix rows cols false in
  let color = board.(y0).(x0) in
  let rec go (y, x) =
    if
      0 <= y && y < rows && 0 <= x && x < cols
      && (not inside.(y).(x))
      && board.(y).(x) = color
    then begin
      inside.(y).(x) <- true;
      List.iter go [ (y + 1, x); (y - 1, x); (y, x + 1); (y, x - 1) ]
    end
  in
  go (y0, x0);
  inside

let corner board p =
  if p mod 2 = 0 then (0, 0)
  else (Array.length board - 1, Array.length board.(0) - 1)

let play board p k =
  let r = region board (corner board p) in
  Array.mapi
    (fun y row -> Array.mapi (fun x c -> if r.(y).(x) then k else c) row)
    board

let size r =
  Array.fold_left (Array.fold_left (fun n s -> if s then n + 1 else n)) 0 r

(** The number of squares Us can guarantee in [depth - p] more plies *)
let rec best ~colors ~depth board p =
  if p = depth then size (region board (0, 0))
  else
    let color q =
      let y, x = corner board q in
      board.(y).(x)
    in
    let values =
      List.init colors Fun.id
      |> List.filter (fun k -> k <> color 0 && k <> color 1)
      |> List.map (fun k -> best ~colors ~depth (play board p k) (p + 1))
    in
    if p mod 2 = 0 then List.fold_left max min_int values
    else List.fold_left min max_int values

let random_board ~rows ~cols ~colors =
  let board =
    Array.init rows (fun _ -> Array.init cols (fun _ -> Random.int colors))
  in
  let c = board.(rows - 1).(cols - 1) in
  if board.(0).(0) = c then board.(0).(0) <- (c + 1) mod colors;
  board

let show_board board =
  String.concat "/"
    (Array.to_list
       (Array.map
          (fun row ->
            String.concat "" (Array.to_list (Array.map string_of_int row)))
          board))

(* ------------------------------------------------------------------------ *)
(* Running                                                                  *)
(* ------------------------------------------------------------------------ *)

let examples =
  [
    [| [| 0; 1 |] |];
    [| [| 0; 2; 1 |] |];
    [| [| 0; 1 |]; [| 2; 1 |] |];
    [| [| 0; 2 |]; [| 2; 1 |] |];
  ]

module Run (P : Protocol.P) = struct
  module F = P.F
  module I = Interaction.Make (P)
  module S = I.S
  module V = Verifier.Make (F)
  module A = Adversary.Make (P)

  (** [V.verifier] with the time spent in its checks added to [time] *)
  let timed_verifier time : I.verifier =
    let timed f =
      let t0 = Sys.time () in
      let r = f () in
      time := !time +. (Sys.time () -. t0);
      r
    in
    {
      Interaction.check_initial =
        (fun c -> timed (fun () -> V.verifier.check_initial c));
      check_round =
        (fun ~op ~var ~degree ~assignment ~claim g ->
          timed (fun () ->
              V.verifier.check_round ~op ~var ~degree ~assignment ~claim g));
      check_final =
        (fun ~matrix ~assignment ~claim ->
          timed (fun () -> V.verifier.check_final ~matrix ~assignment ~claim));
    }

  let show_outcome = function
    | I.Accepted -> "accepted"
    | I.Rejected_initial -> "rejected (initial claim)"
    | I.Rejected_round i -> Printf.sprintf "rejected (round %d)" i
    | I.Rejected_final -> "rejected (final check)"

  let honest ~colors ~depth board =
    let opt = best ~colors ~depth board 0 in
    Printf.printf "board %s, %d colors, depth %d: best score %d\n%!"
      (show_board board) colors depth opt;
    List.iter
      (fun threshold ->
        let t0 = Sys.time () in
        let inst = S.make ~colors ~depth ~threshold board in
        let t_setup = Sys.time () -. t0 in
        let v_time = ref 0. in
        let t0 = Sys.time () in
        let r = I.run ~verifier:(timed_verifier v_time) inst in
        let total = Sys.time () -. t0 in
        Printf.printf
          "  s = %d (%s): %d moves + %d aux vars, %d clauses, %d rounds; %s \
           after %d rounds, %d field elements sent; setup %.3fs, prover %.3fs, \
           verifier %.4fs\n\
           %!"
          threshold
          (if opt >= threshold then "true" else "false")
          (List.length inst.moves) (List.length inst.aux)
          (List.length inst.matrix) (S.rounds inst) (show_outcome r.outcome)
          r.rounds r.field_elements t_setup (total -. !v_time) !v_time)
      [ opt; opt + 1 ]

  let cheat ~colors ~depth ~trials board =
    let threshold = best ~colors ~depth board 0 + 1 in
    let inst = S.make ~colors ~depth ~threshold board in
    Printf.printf "board %s, s = %d (false), p = %s: soundness bound %.4g\n%!"
      (show_board board) threshold (Z.to_string F.p)
      (Q.to_float (A.soundness_bound inst));
    let verifier = V.verifier in
    let tally name make =
      let counts = Hashtbl.create 8 in
      for _ = 1 to trials do
        let r = A.run (make ()) ~verifier inst in
        let key =
          match r.outcome with
          | I.Rejected_round _ -> "rejected (some round)"
          | o -> show_outcome o
        in
        Hashtbl.replace counts key
          (1 + Option.value ~default:0 (Hashtbl.find_opt counts key))
      done;
      Printf.printf "  %-16s %s\n%!" name
        (String.concat ", "
           (List.map
              (fun (k, n) -> Printf.sprintf "%s %d/%d" k n trials)
              (List.sort compare (List.of_seq (Hashtbl.to_seq counts)))))
    in
    tally "false claim" (fun () -> A.false_claim inst);
    tally "adaptive liar" (fun () -> A.liar inst)

  (** On the true claim (s = best), a prover that is honest until a round, then
      lies (see [Adversary.liar_from]). Slow: each run is a full honest prover's
      work. *)
  let lie_midway ~colors ~depth ~trials board =
    let threshold = best ~colors ~depth board 0 in
    let inst = S.make ~colors ~depth ~threshold board in
    let candidates =
      List.filter
        (fun i -> inst.degrees.(i) >= 2)
        (List.init (S.rounds inst) Fun.id)
    in
    let tampered = ref 0 in
    for _ = 1 to trials do
      let round = Random.int (S.rounds inst) in
      match
        (A.run (A.tamper inst ~round) ~verifier:V.verifier inst).outcome
      with
      | I.Rejected_round i when i = round -> incr tampered
      | _ -> ()
    done;
    Printf.printf
      "board %s, s = %d (true), p = %s: one tampered coefficient in a random \
       round rejected in that round %d/%d times\n\
       %!"
      (show_board board) threshold (Z.to_string F.p) !tampered trials;
    let accepted = ref 0 and bound = ref 0. in
    for _ = 1 to trials do
      let round = List.nth candidates (Random.int (List.length candidates)) in
      (* bound for rounds from [round] on *)
      let rest = ref 0 in
      Array.iteri (fun i d -> if i >= round then rest := !rest + d) inst.degrees;
      bound := !bound +. Q.to_float (Q.div (Q.of_int !rest) (Q.of_bigint F.p));
      let r = A.run (A.liar_from inst ~round) ~verifier:V.verifier inst in
      if r.outcome = I.Accepted then incr accepted
    done;
    Printf.printf
      "board %s, s = %d (true), p = %s: liar from a random round accepted \
       %d/%d times (average bound %.4g)\n\
       %!"
      (show_board board) threshold (Z.to_string F.p) !accepted trials
      (!bound /. float_of_int trials)
end

let () =
  let colors = ref 3 and depth = ref 1 and seed = ref 0 in
  let random = ref 0 and rows = ref 1 and cols = ref 3 in
  let cheat = ref false and trials = ref 100 and prime = ref "" in
  let midway = ref 0 and honest = ref true and fast = ref false in
  Arg.parse
    [
      ("--colors", Arg.Set_int colors, "number of colors (default 3)");
      ("--depth", Arg.Set_int depth, "plies (default 1)");
      ( "--random",
        Arg.Set_int random,
        "N: use N random boards instead of the examples" );
      ("--rows", Arg.Set_int rows, "rows of random boards (default 1)");
      ("--cols", Arg.Set_int cols, "columns of random boards (default 3)");
      ("--seed", Arg.Set_int seed, "random seed (default 0)");
      ("--cheat", Arg.Set cheat, "also run the cheating provers");
      ("--trials", Arg.Set_int trials, "runs per cheating prover (default 100)");
      ("--prime", Arg.Set_string prime, "P: work mod P (default 2^127 - 1)");
      ( "--midway",
        Arg.Set_int midway,
        "N: also run N provers that lie from a random round (slow)" );
      ("--no-honest", Arg.Clear honest, "skip the honest runs");
      ("--fast", Arg.Set fast, "use the faster prover (Protocol.Fast)");
    ]
    (fun _ -> raise (Arg.Bad "no positional arguments"))
    "run_protocol [options]";
  Random.init !seed;
  let field =
    if !prime = "" then Prime.field ~check:false (Prime.prime_gt_two_pow 126)
    else Prime.field (Z.of_string !prime)
  in
  let module F = (val field) in
  let prover : (module Protocol.P with type F.t = F.t) =
    if !fast then (module Protocol.Fast (F)) else (module Protocol.Naive (F))
  in
  let module R = Run ((val prover)) in
  let boards =
    if !random = 0 then examples
    else
      List.init !random (fun _ ->
          random_board ~rows:!rows ~cols:!cols ~colors:!colors)
  in
  List.iter
    (fun board ->
      if !honest then R.honest ~colors:!colors ~depth:!depth board;
      if !cheat then R.cheat ~colors:!colors ~depth:!depth ~trials:!trials board;
      if !midway > 0 then
        R.lie_midway ~colors:!colors ~depth:!depth ~trials:!midway board)
    boards
