open Compiler_llvm

(* How to transform LLVM to *)

let unparse_result = function
  | IConst (x, _) -> string_of_int x
  | Register x -> string_of_register x
  | Function f -> string_of_function f

let string_of_op = function
  | Eq -> "eq"
  | Ne -> "ne"
  | Lt -> "slt"
  | Le -> "sle"
  | Gt -> "sgt"
  | Ge -> "sge"

let rec string_of_llvm_type = function
  | I32 -> "i32"
  | I1 -> "i1"
  | Ptr -> "ptr"
  | Struct l -> "{ " ^ String.concat ", " (List.map string_of_llvm_type l) ^ " }"

let unparse_llvm_i = function
  | Addi32 (r,p1,p2) -> string_of_register r ^ " = add nsw i32 " ^ unparse_result p1 ^ ", " ^ unparse_result p2
  | Subi32 (r,p1,p2) -> string_of_register r ^ " = sub nsw i32 " ^ unparse_result p1 ^ ", " ^ unparse_result p2
  | Muli32 (r,p1,p2) -> string_of_register r ^ " = mul nsw i32 " ^ unparse_result p1 ^ ", " ^ unparse_result p2
  | Divi32 (r,p1,p2) -> string_of_register r ^ " = sdiv i32 " ^ unparse_result p1 ^ ", " ^ unparse_result p2
  | Modi32 (r,p1,p2) -> string_of_register r ^ " = srem i32 " ^ unparse_result p1 ^ ", " ^ unparse_result p2
  | Cmp (r, op, p1, p2, t) ->
      string_of_register r ^ " = icmp " ^ string_of_op op ^ " " ^ string_of_llvm_type t ^ " " ^ unparse_result p1 ^ ", " ^ unparse_result p2

  | Br (lab) -> "br label %" ^ string_of_label lab
  | BrI1 (res, lab1, lab2) -> "br i1 " ^ unparse_result res ^ ", label %" ^ string_of_label lab1 ^ ", label %" ^ string_of_label lab2
  | Phi (r, choices, t) ->
      let choice_strs = List.map (fun (res, lab) -> unparse_result res ^ ", %" ^ string_of_label lab) choices in
      string_of_register r ^ " = phi " ^ string_of_llvm_type t ^ " [ " ^ String.concat " ], [ " choice_strs ^ " ]"

  | Call (r, rt, f, pt, p, e) -> string_of_register r ^ " = call " ^ string_of_llvm_type rt ^ " " ^ unparse_result f ^ "(" ^ string_of_llvm_type pt ^ " " ^ unparse_result p ^ ", ptr " ^ unparse_result e ^ ")"
  | Ret (t, r) -> "ret " ^ string_of_llvm_type t ^ " " ^ unparse_result r

  | Alloca (r) -> string_of_register r ^ " = call ptr @malloc(i64 16) "
  | Getelementptr (r, t, re, i) -> string_of_register r ^ " = getelementptr " ^ string_of_llvm_type t ^ ", ptr " ^ unparse_result re ^ ", i32 0, i32 " ^ string_of_int i
  | Store (ct, c, r) -> "store " ^ string_of_llvm_type ct ^ " " ^ unparse_result c ^ ", ptr " ^ unparse_result r
  | Getelementptrs (r, t) -> string_of_register r ^ " = getelementptr " ^ string_of_llvm_type t ^ ", ptr null, i32 1"
  | Ptrtoint (r, re) -> string_of_register r ^ " = ptrtoint ptr " ^ unparse_result re ^ " to i64"
  | Callmalloc (r, re) -> string_of_register r ^ " = call ptr @malloc(i64 " ^ unparse_result re ^ ")"
  | Load (r, ct, c) -> string_of_register r ^ " = load " ^ string_of_llvm_type ct ^ ", ptr " ^ unparse_result c


  | PrintInt (value, newline) ->
    let format = if newline then "@.str_int_nl" else "@.str_int" in
    "  call i32 (ptr, ...) @printf(ptr " ^ format ^
    ", i32 " ^ unparse_result value ^ ")"

  | PrintBool (reg, value, newline) ->
      let format = if newline then "@.str_bool_nl" else "@.str_bool" in
      "  " ^ string_of_register reg ^ " = select i1 " ^
      unparse_result value ^
      ", ptr @.str_true, ptr @.str_false\n" ^
      "  call i32 (ptr, ...) @printf(ptr " ^ format ^
      ", ptr " ^ string_of_register reg ^ ")"
    
let preamble =
  "; ModuleID = 'llang.c'\n"^
  "source_filename = \"llang.c\"\n"^
  "target datalayout = \"e-m:o-i64:64-i128:128-n32:64-S128-Fn32\"\n"^
  "target triple = \"arm64-apple-macosx26.0.0\"\n\n"^
  "@.strfun = private constant [5 x i8] c\"fun\\0A\\00\"\n"^
  "@.str = private unnamed_addr constant [4 x i8] c\"%d\\0A\\00\", align 1\n\n"^
  "@.str_int = private constant [3 x i8] c\"%d\\00\"\n" ^
  "@.str_int_nl = private constant [4 x i8] c\"%d\\0A\\00\"\n" ^
  "@.str_true = private constant [5 x i8] c\"true\\00\"\n" ^
  "@.str_false = private constant [6 x i8] c\"false\\00\"\n" ^
  "@.str_bool = private constant [3 x i8] c\"%s\\00\"\n" ^
  "@.str_bool_nl = private constant [4 x i8] c\"%s\\0A\\00\"\n\n" ^
  "; Function Attrs: noinline nounwind optnone ssp uwtable(sync)\n"

let start_main =
  "define i32 @main() #0 {\n"

let epilogue ret t =
  let final = new_reg () in
  (match t with
      | Ptr -> "  "^string_of_register final^" = call i32 (ptr, ...) @printf(ptr @.strfun)"
      | _ -> "  "^string_of_register final^" = call i32 (ptr, ...) @printf(ptr noundef @.str, "^string_of_llvm_type t^" noundef "^unparse_result ret^")"
  )^
  "\n  ret i32 0\n"^
  "}\n\n"^
  "declare i32 @printf(ptr noundef, ...) #1\n"^
  "declare ptr @malloc(i64)"

let string_of_function f r a l i b = 
  "define " ^ string_of_llvm_type r ^ " " ^ unparse_result (Function f) ^ "(" ^ string_of_llvm_type a ^  " %0, ptr %1) #0 {\n" ^
  List.fold_left (fun acc (l, b) ->
    acc^string_of_label l ^ ":\n" ^
    (List.fold_left (fun acc i -> acc ^ "  " ^ unparse_llvm_i i ^ "\n") "" b)
  ) "" (b@[(l, i)]) ^ "}\n\n"

let string_of_program ast =
  let ret, label, instrs, blocks = compile_program 0 [] ast in

  (* sort functions, since they are appended in order of being completed, not being started*)
  let sorted_functions =
  List.sort (fun (a, _, _, _, _, _) (b, _, _, _, _, _) ->
    compare a b
  ) !functions in
  (*  iterate global array  *)
  let string_of_all_functions = List.fold_left (fun prevstring (func_name, ret_type, arg_type, label, instrs, blocks) ->
    prevstring ^ string_of_function func_name ret_type arg_type label instrs blocks
  ) "" sorted_functions in

  let blocks_text =
    List.fold_left (fun acc (l, b) ->
      acc^string_of_label l ^ ":\n" ^
      (List.fold_left (fun acc i -> acc ^ "  " ^ unparse_llvm_i i ^ "\n") "" b)
    ) "" (blocks@[(label, instrs)])
  in
  let output = preamble ^ string_of_all_functions ^ start_main ^ blocks_text^ epilogue ret (Ast_typed.type_of ast |> llvm_type_of) in
  reset_compiler ();
  output


let write_llvm_text_file ast filename =
  let text = string_of_program ast in
  let oc = open_out filename in
  output_string oc text;
  close_out oc
