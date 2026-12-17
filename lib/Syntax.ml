type idx = int
type lvl = int

type sort = lvl

(* DeBruijn Index idx *)
(* Applicative using lvl *)
type tm
  = Var of idx
  | App of lvl * tm list

type formula
  = All of sort * formula
  | Exist of sort * formula
  | Eq of tm * tm

(* Operations are kinda like our contexts*)

(* An operation args_1 -> ... -> args_n -> ret *)
type op = Op of { args : sort list; ret : sort }

(* A theory presentation *)
type theory = { sorts : int
              ; operations : op list
              ; axioms : formula list
              }

