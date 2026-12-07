{
  open Parser
  exception Lexing_error of string
}

rule read = parse
  | [' ' '\t' '\r' '\n']     { read lexbuf }       (* skip whitespace *)
  | ['0'-'9']+ as i          { INT (int_of_string i) }
  | '+'                      { PLUS }
  | '-'                      { MINUS }
  | '*'                      { TIMES }
  | '/'                      { DIV }
  | '%'                      { MOD }
  | '('                      { LPAREN }
  | ')'                      { RPAREN }

  | "true"                   { TRUE }
  | "false"                  { FALSE }
  | "&&"                     { AND }
  | "||"                     { OR }
  | "not "                   { NOT }

  | "if"                     { IF }
  | "then"                   { THEN }
  | "else"                   { ELSE }

  | "while"                  { WHILE }
  | "do"                     { DO }
  | "end"                    { END }

  | "print"                  { PRINT }
  | "println"                { PRINTLN }

  | "="                      { EQ }
  | "<"                      { LT }
  | ">"                      { GT }
  | "<="                     { LE }
  | ">="                     { GE }
  | "<>"                     { NE }

  | "let"                    { LET }
  | "in"                     { IN }

  | "fun"                    { FUN }
  | "->"                     { ARROW }

  | "new"                    { NEW }
  | ';'                      { SEMICOLON }
  | '!'                      { DEREF }
  | ":="                     { ASSIGN }
  | "unit"                   { TUNIT }
  | "ref"                    { TREF }


  | "int"                    { TINT }
  | "bool"                   { TBOOL }
  | ":"                      { COLON }

  | ['a'-'z' 'A'-'Z'] ['a'-'z' 'A'-'Z' '0'-'9' '_']* as id { ID id }

  | eof                      { EOF }
  | _ as c                   { raise (Lexing_error (Printf.sprintf "Unexpected char: %c" c)) }
