(** Lexer *)

{

open Parser

}

let whitespace = ['\011'-'\r' '\t' ' ']

let id_start = ['a'-'z' 'A'-'Z' '_']
let cid_start = ['A'-'Z']
let id_char = ['a'-'z' 'A'-'Z' '0'-'9' '_']

let ident = id_start id_char*
let cident = cid_start id_char*
let num   =  ['0'-'9']+

rule token = parse
  | whitespace+ { token lexbuf }
  | "\n" { Lexing.new_line lexbuf; token lexbuf }
  | "//" [^ '\n']* { token lexbuf }
  | "return"  { RETURN }
  | "handler" { HANDLER }
  | "with"    { WITH }
  | "handle"  { HANDLE }
  | "let"     { LET }
  | "rec"     { REC }
  | "in"      { IN }
  | "if"      { IF }
  | "then"    { THEN }
  | "else"    { ELSE }
  | "fun"     { FUN }
  | "perform" { PERFORM }
  | "true"    { TRUE }
  | "false"   { FALSE }
  | "<>"      { NEQ }
  | "="       { EQ }
  | "+"       { PLUS }
  | "-"       { MINUS }
  | "*"       { MULT }
  | "->"      { ARROW }
  | "|"       { BAR }
  | "("       { LPAREN }
  | ")"       { RPAREN }
(*   | "{"       { LBRACE }
  | "}"       { RBRACE } *)
  | ";;"      { SEMISEMI }
  | ";"       { SEMICOLON }
  | ","       { COMMA }
  | cident as x { CIDENT x }
  | ident as x { IDENT x }
  | num as x   { NUM (int_of_string x) }
  | eof  { EOF }
  | _ as c {
      Utils.report_error_pp
        lexbuf.lex_start_p
        lexbuf.lex_curr_p
        "Unexpected character: '%s'"
        (Char.escaped c)
    }
