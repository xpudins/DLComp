open Ast
open Ast_typed
open Environment

let type_tern_op t1 t2 t3 =
  match t1, t2, t3 with
  | TBool, TInt, TInt -> TInt
  | TBool, TBool, TBool -> TBool
  | _ -> failwith "Type error in ternary operation"

let type_bin_op op t1 t2 =
  match op, t1, t2 with
  | (Add | Sub | Mul | Div | Mod), TInt, TInt -> TInt
  | (And | Or), TBool, TBool -> TBool
  | (Eq | Ne), TInt, TInt -> TBool
  | (Eq | Ne), TBool, TBool -> TBool
  | (Lt | Le | Gt | Ge), TInt, TInt -> TBool
  | Call, TFunc (tArg, tRet), tArg' when tArg = tArg' -> tRet
  | Call, _, _ -> failwith "Type error in function application"
  | _ -> failwith "Type error in binary operation"

let type_un_op op t =
  match op, t with
  | Neg, TInt -> TInt
  | Not, TBool -> TBool
  | _ -> failwith "Type error in unary operation"

let rec type_synth env = function
  | Ast.Num n -> Ast_typed.Num n

  | Ast.Bool b -> Ast_typed.Bool b

  | Ast.Id var -> Ast_typed.Id (var, (lookup var env))

  | Ast.Let (var, expr, stat) ->
      let exprT = type_synth env expr in
      let env' = begin_scope env in
      let env'' = add_binding var (type_of exprT) env' in
      let statT = type_synth env'' stat in
      let _ = end_scope env'' in
      Ast_typed.Let (var, exprT, statT, type_of statT)

  | Ast.TernOp (e1, e2, e3) ->
      let et1 = type_synth env e1 in
      let et2 = type_synth env e2 in
      let et3 = type_synth env e3 in
      Ast_typed.TernOp (et1, et2, et3, type_tern_op (type_of et1) (type_of et2) (type_of et3))

  | Ast.BinOp (op, e1, e2) ->
      let et1 = type_synth env e1 in
      let et2 = type_synth env e2 in
      Ast_typed.BinOp (op, et1, et2, type_bin_op op (type_of et1) (type_of et2))

  | Ast.UnOp (op, e) -> let e = type_synth env e in Ast_typed.UnOp (op, e, type_un_op op (type_of e))

  | Ast.Func (arg, t, e) ->
      let new_env = env |> begin_scope |> add_binding arg t in
      let e_typed = type_synth new_env e in
      Ast_typed.Func (arg, t, e_typed, TFunc (t, type_of e_typed))

  | Ast.Unit ->
      Ast_typed.Unit

  | Ast.New e ->
      let e_typed = type_synth env e in
      Ast_typed.New (e_typed, TRef (type_of e_typed))

  | Ast.Deref e ->
      let e_typed = type_synth env e in
      (match type_of e_typed with
       | TRef t -> Ast_typed.Deref (e_typed, t)
       | _ -> failwith "Type error: expected a reference")

  | Ast.Assign (e1, e2) ->
      let e1_typed = type_synth env e1 in
      let e2_typed = type_synth env e2 in
      (match type_of e1_typed with
       | TRef t when t = type_of e2_typed ->
           Ast_typed.Assign (e1_typed, e2_typed)
       | _ -> failwith "Type error in reference assignment")

  | Ast.Seq (e1, e2) ->
      let e1_typed = type_synth env e1 in
      let e2_typed = type_synth env e2 in
      Ast_typed.Seq (e1_typed, e2_typed, type_of e2_typed)

  | Ast.While (e1, e2) ->
      let e1_typed = type_synth env e1 in
      let e2_typed = type_synth env e2 in
      if type_of e1_typed = TBool && type_of e2_typed = TUnit then
        Ast_typed.While (e1_typed, e2_typed, TUnit)
      else
        failwith "Invalid while expression"

  | Ast.If (e1, e2) ->
      let e1_typed = type_synth env e1 in
      let e2_typed = type_synth env e2 in
      if type_of e1_typed = TBool && type_of e2_typed = TUnit then
        Ast_typed.If (e1_typed, e2_typed, TUnit)
      else
        failwith "Invalid if expression"

  | Ast.Print e ->
    let e_typed = type_synth env e in
    (match type_of e_typed with
     | TInt | TBool -> Ast_typed.Print (e_typed, TUnit)
     | _ -> failwith "Invalid print expression")

  | Ast.Println e ->
    let e_typed = type_synth env e in
    (match type_of e_typed with
     | TInt | TBool -> Ast_typed.Println (e_typed, TUnit)
     | _ -> failwith "Invalid println expression")


let type_synth ast = type_synth empty ast (* overrides the previous definition *)
