(* This module contains the abstract syntax tree for the language *)

open Symbols

type l_type =
  | TInt
  | TBool
  | TFunc of l_type * l_type

type bin_op =
  | Add
  | Sub
  | Mul
  | Div
  | Mod
  | And
  | Or
  | Eq
  | Ne
  | Lt
  | Le
  | Gt
  | Ge
  | Call

type un_op =
  | Neg
  | Not

type ast =
  | Num of int
  | Bool of bool
  | Id of symbol
  | TernOp of ast * ast * ast
  | BinOp of bin_op * ast * ast
  | UnOp of un_op * ast
  | Let of symbol * ast * ast
  | Func of symbol * l_type * ast
