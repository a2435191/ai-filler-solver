type 'v gen = unit -> 'v
(** The type of variable generators *)

let with_prefix ?(start = 1) pre : string gen =
  let cntr = ref start in
  fun () ->
    let out = pre ^ string_of_int !cntr in
    incr cntr;
    out

let false0 = 0
let true0 = 1

let fresh : int gen =
  let counter = ref 2 in
  fun () ->
    if !counter = max_int then failwith "Ran out of variables"
    else
      let out = !counter in
      incr counter;
      out
