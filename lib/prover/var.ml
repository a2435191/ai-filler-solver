type t = int
type var = t

let false0 = 0
let true0 = 1
let counter = ref 2

let fresh () =
  if !counter = max_int then failwith "Ran out of variables"
  else
    let out = !counter in
    incr counter;
    out
