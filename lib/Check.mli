open Syntax

(* Sort checking for multisorted terms and formulas.
   A context is a sort list whose head is de Bruijn index 0
   (the most recently bound variable). *)

type error =
    | Unknown_sort of sort
    | Unknown_op of lvl
    | Unbound_var of idx
    | Arity_mismatch of { op : lvl; expected : int; got : int }
    | Sort_mismatch of { expected : sort; got : sort }

(* the sort of a term in a context, or why it has none *)
val sort_of : theory -> sort list -> tm -> (sort, error) result

(* a formula is well-sorted: quantified sorts exist, both sides of = agree *)
val check_formula : theory -> sort list -> formula -> (unit, error) result

(* every operation mentions only declared sorts, and every axiom checks in [] *)
val check_theory : theory -> (unit, error) result

val error_to_string : error -> string
