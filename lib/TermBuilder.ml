open Syntax

type 'a tb = int -> 'a

let tm k = k 0

let formula k = k 0

let map (x : 'a tb) (f : 'a -> 'b) : 'b tb =
  fun n -> f (x n)

let bind (x : 'a tb) (f : 'a -> 'b tb) : 'b tb =
  fun n -> f (x n) n

let ret (x : 'a) : 'a tb =
  fun _ -> x

let (let*) = bind
let (let+) = map

let rec sequence (xs : ('a tb) list) : ('a list) tb =
  match xs with
  | [] -> ret []
  | (x :: xs) ->
    let* x = x in
    let* xs = sequence xs in
    ret (x :: xs)

(** level to index of variable *)
let lvl (x : lvl) : tm tb =
  fun n -> Var (n - x - 1)

let scope (k : tm tb -> 'a tb) : 'a tb =
  fun n -> k (lvl n) (n + 1)

let app (f : lvl) (args : (tm tb) list) : tm tb =
  let* args = sequence args in
  ret (App (f, args))

let all (a : sort) (k : tm tb -> formula tb) : formula tb =
  let* phi = scope k in
  ret (All (a, phi))

let eq (x : tm tb) (y : tm tb) : formula tb =
  let* x = x in
  let* y = y in
  ret (Eq (x, y))
