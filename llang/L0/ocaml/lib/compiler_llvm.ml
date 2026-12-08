(* This module compiles the AST to LLVM IR *)

open Ast_typed
open Environment

type register = int

type label = int

let string_of_register n = "%"^string_of_int n
let string_of_function n = "@"^string_of_int n

let string_of_label n = "label_"^string_of_int n

type i_type =
  | I32
  | I1
  | Ptr
  | Struct of i_type list

type cmp_op =
  | Eq
  | Ne
  | Lt
  | Le
  | Gt
  | Ge

type result =
  | IConst of int * i_type
  | Register of register
  | Function of register

type llvm =

  | Br of label
  | BrI1 of result * label * label
  | Phi of register * (result * label) list * i_type

  | Alloca of register
  | Getelementptr of register * i_type * result * int
  | Store of i_type * result * result
  | Getelementptrs of register * i_type
  | Ptrtoint of register * result
  | Callmalloc of register * result
  | Load of register * i_type * result
  | Ret of i_type * result
  | Call of register * i_type * result * i_type * result * result
  | PrintInt of result * bool
  | PrintBool of register * result * bool

  | Addi32 of register * result * result
  | Subi32 of register * result * result
  | Muli32 of register * result * result
  | Divi32 of register * result * result
  | Modi32 of register * result * result
  | Cmp of register * cmp_op * result * result * i_type

let functions : (int * i_type * i_type * label * llvm list * (label * llvm list) list) list ref = ref []

let llvm_type_of = function
  | Ast.TInt -> I32
  | Ast.TBool -> I1
  | Ast.TUnit -> I1
  | Ast.TRef _ -> Ptr
  | Ast.TFunc _ -> Ptr

let count = ref 0
let new_reg = fun () -> count := !count + 1; !count

let reset_compiler = fun () -> count := 0; functions := []
let new_label = new_reg
let new_function = new_reg

let empty_basic_block = []


let build_op op ret r1 r2 t =
  match op, t with
    | Ast.Add, I32 -> Addi32 (ret,r1,r2)
    | Ast.Sub, I32 -> Subi32 (ret,r1,r2)
    | Ast.Mul, I32 -> Muli32 (ret,r1,r2)
    | Ast.Div, I32 -> Divi32 (ret,r1,r2)
    | Ast.Mod, I32 -> Modi32 (ret,r1,r2)
    | Ast.Eq, _ -> Cmp (ret,Eq,r1,r2,t)
    | Ast.Ne, _ -> Cmp (ret,Ne,r1,r2,t)
    | Ast.Lt, _ -> Cmp (ret,Lt,r1,r2,t)
    | Ast.Le, _ -> Cmp (ret,Le,r1,r2,t)
    | Ast.Gt, _ -> Cmp (ret,Gt,r1,r2,t)
    | Ast.Ge, _ -> Cmp (ret,Ge,r1,r2,t)
    | _ -> failwith "Unsupported binary operator in LLVM compilation"


let rec compile_program env l0 b0 = function
  | Num x -> IConst (x,I32), l0, b0, []

  | Bool b -> IConst ((if b then 1 else 0), I1), l0, b0, []

  | Id (v, t) -> (fst (lookup v env), l0, b0, [])

  | Let (var, expr, stat, t) ->
      let r1,l1,b1,bs1 = compile_program env l0 b0 expr in
      let env' = begin_scope env in
      let env'' = add_binding var (r1, type_of expr) env' in
      let r2, l2, b2, bs2 = compile_program env'' l1 b1 stat in
      let _ = end_scope env'' in
      (r2, l2, b2, bs1@bs2)

  | TernOp (e1, e2, e3, t) ->
      let r1,l1,b1,bs1 = compile_program env l0 b0 e1 in

      let label_then = new_label () in
      let r2,l2,b2,bs2 = compile_program env label_then [] e2 in

      let label_else = new_label () in
      let r3,l3,b3,bs3 = compile_program env label_else [] e3 in

      let label_phi = new_label () in

      let bs =
        bs1 @
        [(l1, b1 @ [BrI1 (r1, label_then, label_else)])] @
        bs2 @
        [(l2, b2 @ [Br label_phi])] @
        bs3 @
        [((l3, b3 @ [Br label_phi]))] in

      let ret = new_reg () in
      (Register ret, label_phi, [Phi (ret, [(r2, l2); (r3, l3)], llvm_type_of t )], bs)

  | BinOp (op, e1, e2, t) -> compile_binop env l0 b0 e1 e2 t op

  | UnOp (op, e, t) ->
      let r1,l1,b1,bs1 = compile_program env l0 b0 e in
      let r2 =
        match op with
          | Ast.Neg -> IConst (-1,I32)
          | _ -> failwith "Unsupported unary operator in LLVM compilation"
      in
      let ret = new_reg () in
      (Register ret, l1, b1@[build_op Mul ret r1 r2 I32], bs1)

  | Func (arg, argt, func, funct) ->

      let func_name = new_function () in
      let id_list = get_all_ids env in
      let env_type = Struct ( List.filter_map (fun id -> if id = arg then None else Some (llvm_type_of(snd (lookup id env)))) id_list ) in

      (* start function scope and add its argument to it *)
      let func_env' = begin_scope [] in
      
      (* load variables from %1 and at the same time add them to the scope*)
      let func_env'', env_load_instructions, _ = List.fold_left (fun (env', instructions, i) id ->
        if id = arg then
          (env', instructions, i)
        else
        let var_type = snd (lookup id env) in
        let position_register = new_reg () in
        let value_register = new_reg () in
        let env'' = add_binding id (Register value_register, var_type) env' in
        let new_instructions = [
          Getelementptr (position_register, env_type, Register 1, i);
          Load (value_register, llvm_type_of var_type, Register position_register)
          ] in
          (env'', instructions @ new_instructions, i+1)
          ) (func_env', [], 0) id_list in
      let func_env_final = add_binding arg (Register 0, argt) func_env'' in
      let rt, lt, bt, bst = compile_program func_env_final (new_label ()) env_load_instructions func in
      let ret_type = llvm_type_of (type_of func) in
      let arg_type = llvm_type_of argt in
      let this_func = (func_name, ret_type, arg_type, lt, bt @ [Ret (ret_type, rt)], bst) in

      (* add function to the global array *)
      functions := this_func :: !functions;

      let closure = new_reg () in
      let func_of_closure = new_reg () in
      let env_size = new_reg () in
      let env_size_int = new_reg () in
      let env_address = new_reg () in
      let env_of_closure = new_reg () in
      let base_instructions = [

        (*allocate stack space for function and environment*)
        Alloca (closure);

        (*insert function in allocated stack space*)
        Getelementptr (func_of_closure, Struct [Ptr; Ptr], Register closure, 0);
        Store (Ptr, Function func_name, Register func_of_closure);

          (*allocate heap space for environment*)
          Getelementptrs (env_size, env_type);
          Ptrtoint (env_size_int, Register env_size);
          Callmalloc (env_address, Register env_size_int);

        (*insert environment in allocated stack space*)
        Getelementptr (env_of_closure, Struct [Ptr; Ptr], Register closure, 1);
        Store (Ptr, Register env_address, Register env_of_closure);

      ] in
      (*  insert environment variables in allocated heap space *)
      let env_insertion_instructions, _ = List.fold_left (fun (instructions, i) id ->
        if id = arg then (instructions, i) else
        let var_reg = new_reg () in
        let new_instructions = [
          Getelementptr (var_reg, env_type, Register env_address, i);
          Store (llvm_type_of ( snd (lookup id env)) , fst (lookup id env), Register var_reg)
        ] in
        (instructions @ new_instructions, i+1)
      ) ([], 0) id_list in
      (Register closure, l0, b0@base_instructions@env_insertion_instructions, [])

        | Unit ->
      IConst (0, I1), l0, b0, []

  | New (e, _) ->
      let value, l1, b1, bs1 = compile_program env l0 b0 e in

      (* calculate the size of the value's LLVM type *)
      let size = new_reg () in
      let size_int = new_reg () in
      let address = new_reg () in

      let instructions = [
        Getelementptrs (size, llvm_type_of (type_of e));
        Ptrtoint (size_int, Register size);
        Callmalloc (address, Register size_int);
        Store (llvm_type_of (type_of e), value, Register address)
      ] in

      (Register address, l1, b1 @ instructions, bs1)

  | Deref (e, _) ->
      let address, l1, b1, bs1 = compile_program env l0 b0 e in
      let result = new_reg () in

      let instructions = [
        Load (result, llvm_type_of (type_of e |> function
          | Ast.TRef t -> t
          | _ -> failwith "Expected a reference type"),
          address)
      ] in

      (Register result, l1, b1 @ instructions, bs1)

  | Assign (e1, e2) ->
      let address, l1, b1, bs1 = compile_program env l0 b0 e1 in
      let value, l2, b2, bs2 = compile_program env l1 b1 e2 in

      let instructions = [
        Store (llvm_type_of (type_of e2), value, address)
      ] in

      (* unit is represented by the placeholder value 0 *)
      (IConst (0, I1), l2, b2 @ instructions, bs1 @ bs2)

  | Seq (e1, e2, _) ->
      let _, l1, b1, bs1 = compile_program env l0 b0 e1 in

      (* the sequence has the value of its second expression *)
      let result, l2, b2, bs2 = compile_program env l1 b1 e2 in

      (result, l2, b2, bs1 @ bs2)

  | While (e1, e2, t) ->
      let label_cond = new_label () in
      let label_body = new_label () in
      let label_exit = new_label () in
        
      let r1, l1, b1, bs1 = compile_program env label_cond [] e1 in
      let r2, l2, b2, bs2 = compile_program env label_body [] e2 in

      let bs =
        [(l0, b0 @ [Br label_cond])] @
        bs1 @
        [(l1, b1 @ [BrI1 (r1, label_body, label_exit)])] @
        bs2 @
        [(l2, b2 @ [Br label_cond])] in 

        (IConst (0, I1), label_exit, [], bs)

  | If (e1, e2, t) ->
      let r1,l1,b1,bs1 = compile_program env l0 b0 e1 in

      let label_then = new_label () in
      let label_exit = new_label () in
      
      let r2,l2,b2,bs2 = compile_program env label_then [] e2 in

      let bs =
        bs1 @
        [(l1, b1 @ [BrI1 (r1, label_then, label_exit)])] @
        bs2 @
        [(l2, b2 @ [Br label_exit])] in 
        
        (IConst (0, I1), label_exit, [], bs)

  | Print (e, _) ->
      let value, l1, b1, bs1 = compile_program env l0 b0 e in
      let print_instruction =
        match type_of e with
        | Ast.TInt -> PrintInt (value, false)
        | Ast.TBool -> PrintBool (new_reg (), value, false)
        | _ -> failwith "Invalid print type"
      in
      (IConst (0, I1), l1, b1 @ [print_instruction], bs1)

  | Println (e, _) ->
      let value, l1, b1, bs1 = compile_program env l0 b0 e in
      let print_instruction =
        match type_of e with
        | Ast.TInt -> PrintInt (value, true)
        | Ast.TBool -> PrintBool (new_reg (), value, true)
        | _ -> failwith "Invalid println type"
      in
      (IConst (0, I1), l1, b1 @ [print_instruction], bs1)

  (*copiado do quadro*)
  (*
    fun(x: T) -> E

    1.  V = FV(E) variaveis livres

    2.  gerar struct env_x

    3.  as variaveis V sao os campos da struct env_x

    4.  compilar E onde o ambiente tem requisitos R para as variaveis em env_x
                                                  |- sequenciais/novo contador a partir de %2
                                                  |- e o parametro em %0
                                                  |- %1 e o ambiente

    5.  gerar funcao fun_x
        define T'fun_x(T %0, ptr %1) -> o codigo sao blocos de E

    6. as primeiras linhas sao para colocar as variaveis V nos registos R

    7. retornar a struct e a funcao, no fim escreve-las no LLVM

    8. produzir o valor da closure
      8.1.  alocar na stack espaco espaco para uma closure struct {ptr, ptr}
                                                                    A    A
            %r = alloca ...                                         |    |
                                                                  func  ambiente

      8.2.  preencher a funcao
            %r2 = getelement_ptr %r1, 0
            store %r2 @func_x

      8.3.  criar o ambiente da clusure na heap
            %r3 = call ptr malloc(sizeof(env_x))

      8.4.  preencher com variaveis livres
            | %r4 = getelement_ptr %r3, 0
      para x|
            | store %r4 %rx

            | =
      para y|
            | = %ry
  *)

and

compile_binop env l0 b0 e1 e2 t = function
  | And ->
      let r1,l1,b1,bs1 = compile_program env l0 b0 e1 in

      let label_b = new_label () in
      let r2,l2,b2,bs2 = compile_program env label_b [] e2 in

      let label_phi = new_label () in

      let bs =
        bs1 @
        [(l1, b1 @ [BrI1 (r1, label_b, label_phi)])] @
        bs2 @
        [(l2, b2 @ [Br label_phi])] in

      let ret = new_reg() in
      (Register ret, label_phi, [Phi (ret, [(IConst (0, I1), l1); (r2, l2)], llvm_type_of t )], bs)

  | Or ->
      let r1,l1,b1,bs1 = compile_program env l0 b0 e1 in

      let label_b = new_label () in
      let r2,l2,b2,bs2 = compile_program env label_b [] e2 in

      let label_phi = new_label () in

      let bs =
        bs1 @
        [(l1, b1 @ [BrI1 (r1, label_phi, label_b)])] @
        bs2 @
        [(l2, b2 @ [Br label_phi])] in

      let ret = new_reg () in
      (Register ret, label_phi, [Phi (ret, [(IConst (1, I1), l1); (r2, l2)], llvm_type_of t )], bs)


  | Call ->
    begin match Ast_typed.type_of e1 with
      | Ast.TFunc(pt, rt) ->
          let r1, l1, b1, bs1 = compile_program env l0 b0 e1 in
          let r2, l2, b2, bs2 = compile_program env l1 b1 e2 in
          let function_address = new_reg () in
          let function_pointer = new_reg () in
          let environment_address = new_reg () in
          let environment_pointer = new_reg () in
          let result = new_reg () in
          let instructions = [
            Getelementptr (function_address, Struct [Ptr; Ptr], r1, 0);
            Load (function_pointer, Ptr, Register function_address);
            Getelementptr (environment_address, Struct [Ptr; Ptr], r1, 1);
            Load (environment_pointer, Ptr, Register environment_address);
            Call (result, llvm_type_of rt, Register function_pointer, llvm_type_of pt, r2, Register environment_pointer);
          ] in
          (Register result, l2, b2 @ instructions, bs1@bs2)
    | _ -> failwith "" (*this has been checked before in typing.ml*)
    end

  (*copiado do quadro*)
  (*
    E1 E2

    1.  compilar E1(%r1), E2(%r2)
                     |
                     V
                  closure   struct {ptr, ptr}
                                     A    A
                                     |    |
                                   func  env

    2.  ir buscar o contador funcs e do ambiente

          %r' = getelement_ptr %r1, 0
          %rc = load ptr %r'
          %r'' = getelement_ptr %r1,1
          %re = load ptr %r''
          %rf = call T' %rc(%r2, %re)
  *)

  | op ->
      let r1,l1,b1,bs1 = compile_program env l0 b0 e1 in
      let r2,l2,b2,bs2 = compile_program env l1 b1 e2 in
      let ret = new_reg () in
      (Register ret, l2, b2@[build_op op ret r1 r2 (llvm_type_of (type_of e1))], bs1@bs2)

let compile_program:(label -> llvm list -> Ast_typed.ast_typed -> result * label * llvm list * (label * llvm list) list) = compile_program empty
(* overrides the previous declaration*)
