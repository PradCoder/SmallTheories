module TB = TermBuilder
open Syntax

(* f is level so think about counting regularly like an array *)
(* remember lvl is actually the name/position of a variable, and idx is also the name/position of a variable *)
let associativity (a : sort) (f : lvl) = (* we define sort a and level f*)
  TB.formula @@ (* Construct a formula *)
  TB.all a @@ fun x -> TB.all a @@ fun y -> TB.all a @@ fun z -> (*forall x y z: a *)
    TB.eq (TB.app f [x; TB.app f [y; z]]) (TB.app f [TB.app f [x; y]; z]) (* a . (b . c) = (a . b) .c *)

(* Commutativity *)
let commutativity (a : sort) (f : lvl) = (* we define sort a and level f*)
  TB.formula @@ (* Construct a formula *)
  TB.all a @@ fun x -> TB.all a @@ fun y -> (*forall x y: a *)
    TB.eq (TB.app f [x; y]) (TB.app f [y; x]) (* x . y = y . x*)

(* Identity-r, Identity-l *)
(* exists e : forall a  : a . e = a /\ e . a = a *)

(* Inverse *)
(*forall a  :  exists y : a . y = e /\ y . a = e *)
