[@@@ocaml.text "/*"]

(** Copyright 2021-2024, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

type lowered =
  | Var of string
  | Abs of string * lowered
  | App of lowered * lowered * lowered list
  | Let of string * lowered * lowered
  | Const of int
[@@deriving show]

type error = string

val if_check_name : string
val constructing_fun_name : string
val check_constr_id_name : string
val get_field_name : string
val err_name : string
val z_combinator : string Ast.t
val lower : string Ast.t -> (lowered, error) result
