
%{
open Ast
open Symbols

(* To see parser errors, run with:
   ocamlyacc -v -b /tmp/parser_debug parser.mly
*)
%}

%token <int> INT
%token PLUS MINUS TIMES DIV MOD LPAREN RPAREN EOF
%token TRUE FALSE AND OR NOT
%token EQ NE LT LE GT GE
%token IF THEN ELSE
%token <string> ID
%token LET IN
%token FUN ARROW
%token TINT TBOOL TUNIT TREF COLON
%token NEW DEREF ASSIGN SEMICOLON
%token WHILE DO END PRINT PRINTLN

%start main
%type <Ast.ast> main

%%

main:
  | cond EOF                         { $1 }

cond:
  | FUN LPAREN ID COLON l_type RPAREN ARROW cond
                                     { Func ((new_symbol $3), $5, $8) }
  | LET ID EQ cond IN cond           { Let ((new_symbol $2), $4, $6) }
  | IF cond THEN cond ELSE cond      { TernOp ($2, $4, $6) }
  | seq                              { $1 }

seq:
  | nonseq SEMICOLON cond            { Seq ($1, $3) }
  | nonseq                           { $1 }

nonseq:
  | assign                           { $1 }
  | IF cond THEN cond                { If ($2, $4) }
  | WHILE cond DO cond END           { While ($2, $4) }
  | PRINT disj                       { Print $2 }
  | PRINTLN disj                     { Println $2 }

assign:
  | disj ASSIGN assign               { Assign ($1, $3) }
  | disj                             { $1 }

disj:
  | disj OR conj                     { BinOp (Or, $1, $3) }
  | conj                             { $1 }

conj:
  | conj AND bterm                   { BinOp (And, $1, $3) }
  | bterm                            { $1 }

bterm:
  | NOT bterm                        { UnOp (Not, $2) }
  | comp                             { $1 }

comp:
  | comp EQ expr                     { BinOp (Eq, $1, $3) }
  | comp NE expr                     { BinOp (Ne, $1, $3) }
  | comp LT expr                     { BinOp (Lt, $1, $3) }
  | comp LE expr                     { BinOp (Le, $1, $3) }
  | comp GT expr                     { BinOp (Gt, $1, $3) }
  | comp GE expr                     { BinOp (Ge, $1, $3) }
  | expr                             { $1 }

expr:
  | expr PLUS term                   { BinOp (Add, $1, $3) }
  | expr MINUS term                  { BinOp (Sub, $1, $3) }
  | term                             { $1 }

term:
  | term TIMES call                  { BinOp (Mul, $1, $3) }
  | term DIV call                    { BinOp (Div, $1, $3) }
  | term MOD call                    { BinOp (Mod, $1, $3) }
  | call                             { $1 }

call:
  | MINUS factor                     { UnOp (Neg, $2) }
  | call factor                      { BinOp (Call, $1, $2) }
  | factor                           { $1 }

factor:
  | INT                              { Num $1 }
  | TRUE                             { Bool true }
  | FALSE                            { Bool false }
  | ID                               { Id (new_symbol $1) }
  | LPAREN RPAREN                    { Unit }
  | NEW factor                       { New $2 }
  | DEREF factor                     { Deref $2 }
  | LPAREN cond RPAREN               { $2 }

l_type:
  | type_atom ARROW l_type           { TFunc ($1, $3) }
  | type_atom                        { $1 }

type_atom:
  | TREF type_atom                   { TRef $2 }
  | btype                            { $1 }
  | LPAREN l_type RPAREN             { $2 }

btype:
  | TINT                             { TInt }
  | TBOOL                            { TBool }
  | TUNIT                            { TUnit }
