[@@@ocaml.text "/*"]

(** Copyright 2021-2024, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

open Lambda_lib
open Secd

let straight_to_instrs s =
  let instrs =
    Parser.parse s
    |> Result.get_ok
    |> Normal.lower
    |> Debruijn.to_debruijn
    |> Result.get_ok
    |> compile
  in
  instrs
;;

let straight_to_eval = Fun.compose Result.get_ok (Fun.compose eval straight_to_instrs)

let%test _ =
  match straight_to_eval "let x = 5 in x" with
  | Const 5 -> true
  | _ -> false
;;

let%test _ =
  match straight_to_eval "let id = fun x -> x in id 5" with
  | Const 5 -> true
  | _ -> false
;;

let%test _ =
  match straight_to_eval "let inc = fun n -> n + 1 in inc 4" with
  | Const 5 -> true
  | _ -> false
;;

let%test _ =
  match straight_to_eval "let c = fun n -> if n then 5 else 10 in c (0 + 1)" with
  | Const 5 -> true
  | _ -> false
;;

let%test _ =
  match
    straight_to_eval
      "let rec sum = fun n -> if n = 0 then 0 else (sum (n - 1)) + n in sum 5"
  with
  | Const 15 -> true
  | _ -> false
;;

let%test _ =
  let txt =
    "let rec fib = fun n -> if n = 0 then 0 else if n = 1 then 1 else fib (n - 1) + fib \
     (n - 2) in fib 10"
  in
  match straight_to_eval txt with
  | Const 55 -> true
  | x ->
    Format.eprintf "%s" (show_instr x);
    false
;;

let%test "fact" =
  match
    straight_to_instrs
      "let rec fac = fun n -> if n <= 1 then 1 else n * fac (n - 1) in fac 5"
    |> eval
  with
  | Result.Ok (Const 120) -> true
  | Result.Error msg ->
    Format.eprintf "%s" msg;
    false
  | _ -> false
;;

let%test "match simple" =
  match
    "type lst = Cons of 2 | Nil of 0 in match Cons(1, Nil ()) with | Cons (x, _) -> x"
    |> straight_to_instrs
    |> eval
  with
  | Result.Ok (Const 1) -> true
  | Result.Ok x ->
    Format.eprintf "%s" (show_instr x);
    false
  | Result.Error msg ->
    Format.eprintf "%s" msg;
    false
  | _ -> false
;;

let%test "listsum" =
  let program =
    "type lst = Cons of 2 | Nil of 0 in let rec sum = fun lst -> match lst with | Cons \
     (x, xs) -> x + sum xs | Nil -> 0 in sum (Cons(1, Cons(2, Cons(3, Nil()))))"
  in
  let instrs = straight_to_instrs program in
  match eval instrs with
  | Result.Ok (Const 6) -> true
  | Result.Ok _ -> false
  | Result.Error msg ->
    Format.eprintf "%s" msg;
    false
;;

let%test "listmap" =
  let program =
    "type lst = Cons of 2 | Nil of 0 in let rec map = fun f -> fun lst -> match lst with \
     | Cons (x, xs) -> Cons (f x, map f xs) | Nil() -> Nil()  in let mylst = Cons(1, \
     Cons(2, Cons(3, Nil()))) in let sqr = fun x -> x * x in let newlst = map sqr mylst \
     in match newlst with | Cons (x, Cons(y, Cons (z, _))) -> z"
  in
  let instrs = straight_to_instrs program in
  match eval instrs with
  | Result.Ok (Const 9) -> true
  | Result.Ok x ->
    Format.eprintf "%s" (show_instr x);
    false
  | Result.Error msg ->
    Format.eprintf "%s" msg;
    false
;;

let%test "listfold" =
  let program =
    "type lst = Cons of 2 | Nil of 0 in let rec map = fun f -> fun lst -> match lst with \
     | Cons (x, xs) -> Cons (f x, map f xs) | Nil() -> Nil() in let mylst = Cons(1, \
     Cons(2, Cons(3, Nil()))) in let rec fold = fun folder -> fun st -> fun lst -> match \
     lst with | Cons(x, xs) -> let newst = folder st x in fold folder newst xs | Nil() \
     -> st in let add = fun x -> fun y -> x + y in let sum = fold add 0 in sum mylst"
  in
  let instrs = straight_to_instrs program in
  match eval instrs with
  | Result.Ok (Const 6) -> true
  | Result.Ok x ->
    Format.eprintf "%s" (show_instr x);
    false
  | Result.Error msg ->
    Format.eprintf "%s" msg;
    false
;;
