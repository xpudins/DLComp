
open Ast
open Symbols
open Environment
open Parser_utils

type value =
  | Int of int
  | Bool of bool
  | UnitValue
  | Reference of int
  | Closure of symbol * ast * value env

(* Memory is separate from the environment. *)
type store = {
  cells : (int, value) Hashtbl.t;
  mutable next_location : int;
}

let new_store () = {
  cells = Hashtbl.create 16;
  next_location = 0;
}

let allocate store value =
  let location = store.next_location in
  store.next_location <- location + 1;
  Hashtbl.add store.cells location value;
  Reference location

let read_reference store = function
  | Reference location ->
      (match Hashtbl.find_opt store.cells location with
       | Some value -> value
       | None -> failwith "Invalid reference")
  | _ -> failwith "Expected a reference"

let write_reference store reference value =
  match reference with
  | Reference location ->
      if Hashtbl.mem store.cells location then
        Hashtbl.replace store.cells location value
      else
        failwith "Invalid reference"
  | _ -> failwith "Expected a reference"

let value_from_int n = Int n
let value_from_bool b = Bool b

let int_from_value = function
  | Int n -> n
  | _ -> failwith "Expected an integer value"

let bool_from_value = function
  | Bool b -> b
  | _ -> failwith "Expected a boolean value"

let string_of_value = function
  | Int n -> string_of_int n
  | Bool b -> string_of_bool b
  | UnitValue -> "()"
  | Reference _ -> "<ref>"
  | Closure (id, e, _) ->
      "fun " ^ string_of_symbol id ^ " -> " ^ unparse_ast e

let native_eval_un_op op v =
  match op with
  | Neg -> value_from_int (- (int_from_value v))
  | Not -> value_from_bool (not (bool_from_value v))

let rec eval_in_env env store = function
  | Num n -> value_from_int n

  | Bool b -> value_from_bool b

  | Unit -> UnitValue

  | Id v -> lookup v env

  | Let (var, expr, stat) ->
      let varValue = eval_in_env env store expr in
      let env' = begin_scope env in
      let env'' = add_binding var varValue env' in
      eval_in_env env'' store stat

  | TernOp (e1, e2, e3) ->
      let v1 = bool_from_value (eval_in_env env store e1) in
      if v1 then
        eval_in_env env store e2
      else
        eval_in_env env store e3

  | Func (id, _, e) ->
      Closure (id, e, env)

  | New e ->
      let value = eval_in_env env store e in
      allocate store value

  | Deref e ->
      let reference = eval_in_env env store e in
      read_reference store reference

  | Assign (e1, e2) ->
      let reference = eval_in_env env store e1 in
      let value = eval_in_env env store e2 in
      write_reference store reference value;
      UnitValue

  | Seq (e1, e2) ->
      let _ = eval_in_env env store e1 in
      eval_in_env env store e2

  | While (e1, e2) ->
      let rec loop () =
        let condition = bool_from_value (eval_in_env env store e1) in
        if condition then (
          let _ = eval_in_env env store e2 in
          loop ()
        )
        else
          UnitValue
      in
      loop ()

  | If (e1, e2) ->
        let v1 = bool_from_value (eval_in_env env store e1) in
      if v1 then
        eval_in_env env store e2
      else
        UnitValue

  | BinOp (And, e1, e2) ->
      let v1 = bool_from_value (eval_in_env env store e1) in
      if v1 then
        value_from_bool (bool_from_value (eval_in_env env store e2))
      else
        value_from_bool false

  | BinOp (Or, e1, e2) ->
      let v1 = bool_from_value (eval_in_env env store e1) in
      if v1 then
        value_from_bool true
      else
        value_from_bool (bool_from_value (eval_in_env env store e2))

  | BinOp (op, e1, e2) ->
      let v1 = eval_in_env env store e1 in
      let v2 = eval_in_env env store e2 in
      native_eval_bin_op store op v1 v2

  | UnOp (op, e) ->
      native_eval_un_op op (eval_in_env env store e)

  | Print e ->
        let value = eval_in_env env store e in
        print_string (string_of_value value);
        UnitValue

  | Println e ->
      let value = eval_in_env env store e in
      print_string (string_of_value value);
      print_newline ();
      UnitValue

and native_eval_bin_op store op v1 v2 =
  match op with
  | Add -> value_from_int (int_from_value v1 + int_from_value v2)
  | Sub -> value_from_int (int_from_value v1 - int_from_value v2)
  | Mul -> value_from_int (int_from_value v1 * int_from_value v2)
  | Div -> value_from_int (int_from_value v1 / int_from_value v2)
  | Mod -> value_from_int (int_from_value v1 mod int_from_value v2)
  | And -> value_from_bool (bool_from_value v1 && bool_from_value v2)
  | Or -> value_from_bool (bool_from_value v1 || bool_from_value v2)
  | Eq -> value_from_bool (v1 = v2)
  | Ne -> value_from_bool (v1 <> v2)
  | (Lt | Le | Gt | Ge) ->
      begin match v1, v2 with
      | Int n1, Int n2 ->
          (match op with
           | Lt -> value_from_bool (n1 < n2)
           | Le -> value_from_bool (n1 <= n2)
           | Gt -> value_from_bool (n1 > n2)
           | Ge -> value_from_bool (n1 >= n2)
           | _ -> assert false)
      | Bool b1, Bool b2 ->
          (match op with
           | Lt -> value_from_bool (b1 < b2)
           | Le -> value_from_bool (b1 <= b2)
           | Gt -> value_from_bool (b1 > b2)
           | Ge -> value_from_bool (b1 >= b2)
           | _ -> assert false)
      | _ ->
          failwith "Unsupported binary operator for non matching types"
      end
  | Call ->
      begin match v1 with
      | Closure (id, e, env_closure) ->
          let env' = begin_scope env_closure in
          let env'' = add_binding id v2 env' in
          eval_in_env env'' store e
      | _ ->
          failwith "Value not a function, cannot be called."
      end

(* Each top-level evaluation gets a fresh store. All recursive evaluations
   and function calls within it share that same store. *)
let eval ast =
  eval_in_env empty (new_store ()) ast
