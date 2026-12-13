type 'v literal = Pos of 'v | Neg of 'v

type 'v clause = 'v literal list
(** or'ed *)

type 'v t = 'v clause list
(** and'ed *)

type 'v cnf = 'v t
