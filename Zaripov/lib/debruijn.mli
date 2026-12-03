[@@@ocaml.text "/*"]

(** Copyright 2021-2024, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

type de_bruijn =
  | Const of int
  | Var of int
  | Abs of de_bruijn
  | App of de_bruijn * de_bruijn * de_bruijn list
  | Let of de_bruijn * de_bruijn

type error = string

val to_debruijn : Normal.lowered -> (de_bruijn, error) result
