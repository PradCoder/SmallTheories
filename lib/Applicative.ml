open Functor

module type APPLICATIVE = sig
    include FUNCTOR
    val pure : 'a -> 'a t
    val apply : ('a -> 'b) t -> 'a t -> 'b t
end
