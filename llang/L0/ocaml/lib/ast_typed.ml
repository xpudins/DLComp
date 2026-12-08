(* This module contains the typed abstract syntax tree for the language *)

open Symbols
open Ast

type ast_typed =
  | Num of int
  | Bool of bool
  | Id of symbol * l_type
  | TernOp of ast_typed * ast_typed * ast_typed * l_type
  | BinOp of Ast.bin_op * ast_typed * ast_typed * l_type
  | UnOp of Ast.un_op * ast_typed * l_type
  | Let of symbol * ast_typed * ast_typed * l_type
  | Func of symbol * l_type * ast_typed * l_type
  | Unit
  | New of ast_typed * l_type
  | Deref of ast_typed * l_type
  | Assign of ast_typed * ast_typed
  | Seq of ast_typed * ast_typed * l_type
  | While of ast_typed * ast_typed * l_type
  | If of ast_typed * ast_typed * l_type
  | Print of ast_typed * l_type
  | Println of ast_typed * l_type

let type_of = function
  | Num _ -> TInt
  | Bool _ -> TBool
  | Id (_, t) -> t
  | TernOp (_, _, _, t) -> t
  | BinOp (_, _, _, t) -> t
  | UnOp (_, _, t) -> t
  | Let (_, _, _, t) -> t
  | Func (_, _, _, t) -> t
  | Unit -> TUnit
  | New (_, t) -> t
  | Deref (_, t) -> t
  | Assign _ -> TUnit
  | Seq (_, _, t) -> t
  | While (_, _, t) -> t
  | If (_, _, t) -> t
  | Print (_, t) -> t
  | Println (_, t) -> t