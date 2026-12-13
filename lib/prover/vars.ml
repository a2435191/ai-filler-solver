type 'v t = unit -> 'v
(** The type of variable generators *)

type 'v gen = 'v t

let with_prefix pre ?(start = 1) : string t =
  let cntr = ref start in
  fun () ->
    let out = pre ^ string_of_int !cntr in
    incr cntr;
    out

let false0 = 0
let true0 = 1

let fresh : int t =
  let counter = ref 2 in
  fun () ->
    if !counter = max_int then failwith "Ran out of variables"
    else
      let out = !counter in
      incr counter;
      out
