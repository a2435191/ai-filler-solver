(** A finite field with prime characteristic *)
module type Field = sig
  val p : Z.t
  (** prime characteristic of the field *)
  (* TODO *)
end

let field p : (module Field) =
  (module struct
    let p = p
  end)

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
