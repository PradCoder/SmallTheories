open Syntax

type 'a tb

val tm : tm tb -> tm
val formula : formula tb -> formula

val app : lvl -> (tm tb) list -> tm tb

val all : sort -> (tm tb -> formula tb) -> formula tb
val eq : tm tb -> tm tb -> formula tb

(* binding operators, for writing builders outside this module *)
val ( let* ) : 'a tb -> ('a -> 'b tb) -> 'b tb
val ( let+ ) : 'a tb -> ('a -> 'b) -> 'b tb
