open Llang.Parser_utils
open Llang.Interpreter
open Llang.Typing
open Llang.Compiler_llvm

let fail msg =
  prerr_endline msg;
  exit 1

let read_file filename =
  try
    let ic = open_in filename in
    Fun.protect
      ~finally:(fun () -> close_in ic)
      (fun () ->
        let len = in_channel_length ic in
        really_input_string ic len)
  with _ ->
    fail "input error"

let parse source =
  try parse_string source
  with _ -> failwith "syntax error"

let typecheck ast =
  try type_synth ast
  with _ -> failwith "type error"

let run_interpreter ast =
  try
    ast |> eval |> string_of_value |> print_endline
  with _ ->
    failwith "runtime error"

let run_compiler ast_typed =
  try
    Llang.Llvm_utils.string_of_program ast_typed |> print_endline;
  with _ ->
    fail "compile error"

let run_file mode filename =
  let source = read_file filename in
  let ast = parse source in
  let ast_typed = typecheck ast in

  match mode with
  | `Interpret -> run_interpreter ast
  | `Compile -> run_compiler ast_typed

let run_stdin () =
  try
    while true do
      let line = read_line () in
      try
        let ast = parse line in
        let _ast_typed = typecheck ast in
        run_interpreter ast
      with
        | Failure msg -> prerr_endline msg
        | _ -> prerr_endline "runtime error"
    done
  with End_of_file -> ()

let () =
  match Array.to_list Sys.argv with
  | [_; "-i"] ->
      run_stdin ()

  | [_; "-i"; filename] ->
      run_file `Interpret filename

  | [_; "-c"; filename] ->
      run_file `Compile filename

  | _ ->
      prerr_endline "Usage: llang -i [file] | llang -c file";
      exit 1
