open Applicative

module type MONAD = sig
    include APPLICATIVE
    val bind : 'a t -> ('a -> 'b t) -> 'b t
end

module Monad_ops (M : MONAD) = struct
  let ( <$> ) = M.map
  let ( <*> ) = M.apply
  let ( >>= ) = M.bind

  let ( let* ) = M.bind
  let ( let+ ) x f = M.map f x
  let ( and+ ) a b = M.apply (M.map (fun x y -> (x,y)) a) b
end
