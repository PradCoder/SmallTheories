(*
This is from working with an LLM
Temporary library for checking examples as I build them
 *)
open Syntax

type error =
    | Unknown_sort of sort
    | Unknown_op of lvl
    | Unbound_var of idx
    | Arity_mismatch of { op : lvl; expected : int; got : int }
    | Sort_mismatch of { expected : sort; got : sort }

let ( let* ) = Result.bind

let nth_opt xs i = if i < 0 then None else List.nth_opt xs i

let check_sort (thy : theory) (s : sort) : (unit, error) result =
  if 0 <= s && s < thy.sorts then Ok () else Error (Unknown_sort s)

let expect (expected : sort) (got : sort) : (unit, error) result =
  if expected = got then Ok () else Error (Sort_mismatch { expected; got })

(* run f on each element, stopping at the first error *)
let rec all_ok (f : 'a -> (unit, error) result) (xs : 'a list) : (unit, error) result =
  match xs with
  | [] -> Ok ()
  | x :: rest ->
    let* () = f x in
    all_ok f rest

let get_args_from_op (Op r) = r.args
let get_ret_from_op (Op r) = r.ret

let rec sort_of (thy : theory) (ctx : sort list) (t : tm) : (sort, error) result =
  match t with
  | Var i -> Option.to_result ~none:(Unbound_var i) (nth_opt ctx i)
  | App (f, ts) ->
    let* o = Option.to_result ~none:(Unknown_op f) (nth_opt thy.operations f) in
    let expected = List.length (get_args_from_op o) and got = List.length ts in
    if expected <> got then Error (Arity_mismatch { op = f; expected; got })
    else
      let* () =
        all_ok
          (fun (a, t) ->
             let* s = sort_of thy ctx t in
             expect a s)
          (List.combine (get_args_from_op o) ts)
      in
      Ok (get_ret_from_op o)

let rec check_formula (thy : theory) (ctx : sort list) (phi : formula) : (unit, error) result =
  match phi with
  | All (s, body) ->
    let* () = check_sort thy s in
    check_formula thy (s :: ctx) body
  | Eq (a, b) ->
    let* sa = sort_of thy ctx a in
    let* sb = sort_of thy ctx b in
    expect sa sb
  | Exist (s, body) ->
    let* () = check_sort thy s in
    check_formula thy (s :: ctx) body

let check_theory (thy : theory) : (unit, error) result =
  let* () = all_ok (fun o -> all_ok (check_sort thy) ((get_ret_from_op o) :: (get_args_from_op o))) thy.operations in
  all_ok (check_formula thy []) thy.axioms

let error_to_string = function
  | Unknown_sort s -> Printf.sprintf "unknown sort %d" s
  | Unknown_op f -> Printf.sprintf "unknown operation %d" f
  | Unbound_var i -> Printf.sprintf "unbound variable %d" i
  | Arity_mismatch { op; expected; got } ->
    Printf.sprintf "operation %d expects %d argument(s), got %d" op expected got
  | Sort_mismatch { expected; got } -> Printf.sprintf "expected sort %d, got sort %d" expected got
