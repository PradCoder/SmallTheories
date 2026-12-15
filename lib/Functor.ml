module type FUNCTOR = sig
  type 'a t
  val map : ('a -> 'b) -> 'a t -> 'b t
end

module Functor_ops (F : FUNCTOR) = struct
  let ( <$> ) f x = F.map f x
end
