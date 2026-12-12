(** Lexer *)

{

open Parser

exception SyntaxError of string

}

let whitespace = ['\011'-'\r' '\t' ' ']

let id_start = ['a'-'z' 'A'-'Z' '_']
let cid_start = ['A'-'Z']
let id_char = ['a'-'z' 'A'-'Z' '0'-'9' '_']

let ident = id_start id_char*
let cident = cid_start id_char*

let digit     = ['0'-'9']
let hex_digit = ['0'-'9' 'a'-'f' 'A'-'F']
let oct_digit = ['0'-'7']
let bin_digit = ['0'-'1']

let dec_int = digit+
let hex_int = '0' ['x' 'X'] hex_digit+
let oct_int = '0' ['o' 'O'] oct_digit+
let bin_int = '0' ['b' 'B'] bin_digit+

let num = dec_int | hex_int | oct_int | bin_int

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
  | "^"       { CARET }
  | '"'      { read_string (Buffer.create 17) lexbuf }
  | cident as x { CIDENT x }
  | ident as x { IDENT x }
  | num as x   { NUM (int_of_string x) }
  | '0' ['b' 'B' 'o' 'O' 'x' 'X'] ['0'-'9' 'a'-'z' 'A'-'Z']* as badnum
    { raise (SyntaxError ("Malformed integer literal: " ^ badnum)) }
  | eof  { EOF }
  | _ as c {
      Utils.report_error_pp
        lexbuf.lex_start_p
        lexbuf.lex_curr_p
        "Unexpected character: '%s'"
        (Char.escaped c)
    }

and read_string buf = parse
  | '"'       { STRING (Buffer.contents buf) }
  | '\\' '\\' { Buffer.add_char buf '\\'; read_string buf lexbuf }
  | '\\' '"'  { Buffer.add_char buf '"'; read_string buf lexbuf }
  | '\\' 'b'  { Buffer.add_char buf '\b'; read_string buf lexbuf }
  | '\\' 'n'  { Buffer.add_char buf '\n'; read_string buf lexbuf }
  | '\\' 'r'  { Buffer.add_char buf '\r'; read_string buf lexbuf }
  | '\\' 't'  { Buffer.add_char buf '\t'; read_string buf lexbuf }
  | '\n'      { Lexing.new_line lexbuf; Buffer.add_char buf '\n'; read_string buf lexbuf }
  | [^ '"' '\\' '\n']+
    { Buffer.add_string buf (Lexing.lexeme lexbuf);
      read_string buf lexbuf
    }
  | '\\' _    { raise (SyntaxError ("Illegal escape sequence: " ^ Lexing.lexeme lexbuf)) }
  | eof       { raise (SyntaxError "Unterminated string literal") }