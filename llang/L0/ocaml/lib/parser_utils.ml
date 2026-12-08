(* This module contains the unparser functions for the language *)

open Symbols
open Ast

(* Parser utilities *)

let parse_lexbuf lb =
  try Parser.main Lexer.read lb with
  | Parsing.Parse_error ->
      let pos = lb.Lexing.lex_curr_p in
      let col = pos.pos_cnum - pos.pos_bol in
      failwith (Printf.sprintf "Parse error at line %d, column %d" pos.pos_lnum col)

let parse_string s =
  Lexing.from_string s |> parse_lexbuf

(* Unparser functions *)

let unparse_bin_op = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Mod -> "%"
  | And -> "&&"
  | Or -> "||"
  | Eq -> "="
  | Ne -> "<>"
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="
  | Call -> " "

let unparse_un_op = function
  | Neg -> "-"
  | Not -> "not "

let rec string_of_btype = function
  | TInt -> "int"
  | TBool -> "bool"
  | TUnit -> "unit"
  | TRef t -> "ref " ^ string_of_btype t
  | TFunc (t1, t2) -> string_of_btype t1 ^ " -> " ^ string_of_btype t2


let rec unparse_ast = function
  | Num x -> string_of_int x

  | Bool b -> string_of_bool b

  | Id v -> string_of_symbol v

  | TernOp (e1, e2, e3) -> ("if " ^ unparse_ast e1 ^ " then " ^ unparse_ast e2 ^ " else " ^ unparse_ast e3 )

  | BinOp (op, e1, e2) -> (unparse_ast e1 ^ " " ^ unparse_bin_op op ^ " " ^ unparse_ast e2)

  | UnOp (op, e1) -> (unparse_un_op op ^ unparse_ast e1)

  | Let (var, expr, stat) -> ("let " ^ string_of_symbol var ^ " = " ^ unparse_ast expr ^ " in " ^ unparse_ast stat)

  | Func (id, t, e1) -> "fun (" ^ string_of_symbol id ^ " : " ^ string_of_btype t ^ ") -> " ^ unparse_ast e1
  
  | Unit -> "()"

  | New e -> "new " ^ unparse_ast e

  | Deref e -> "!" ^ unparse_ast e

  | Assign (e1, e2) ->
      unparse_ast e1 ^ " := " ^ unparse_ast e2

  | Seq (e1, e2) ->
      unparse_ast e1 ^ "; " ^ unparse_ast e2

  | While (e1, e2) -> "while " ^ unparse_ast e1 ^ " do " ^ unparse_ast e2 ^ " end"
  
  | If (e1, e2) -> "if " ^ unparse_ast e1 ^ " then " ^ unparse_ast e2

  | Print e -> "print " ^ unparse_ast e

  | Println e -> "println " ^ unparse_ast e