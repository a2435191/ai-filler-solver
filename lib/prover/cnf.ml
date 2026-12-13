type literal = Pos of Var.t | Neg of Var.t

type clause = literal list
(** or'ed *)

type t = clause list
(** and'ed *)

type cnf = t
