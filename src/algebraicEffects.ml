(** The main module of the interpreter *)

let parse_file fname =
  let chan =
    try open_in fname with
    | Sys_error msg ->
      Printf.eprintf "Error: %s\n" msg;
      exit 1
  in
  let lexbuf = Lexing.from_channel chan in
  lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with pos_fname = fname };
  try
    let program = Parser.program Lexer.token lexbuf in
    close_in chan;
    program
  with
  | Parser.Error ->
    Utils.report_error_pp
      lexbuf.lex_start_p
      lexbuf.lex_curr_p
      "unexpected token `%s'"
      (Lexing.lexeme lexbuf)


let parse s = 
  let lexbuf = Lexing.from_string s in
  try
    Parser.program Lexer.token lexbuf
  with 
  | Parser.Error ->
    Utils.report_error_pp
      lexbuf.lex_start_p
      lexbuf.lex_curr_p
      "unexpected token `%s'"
      (Lexing.lexeme lexbuf)


let pipeline fname =
  fname
  |> parse_file
  (* |> TypeCheck.check_program *)
  (* |> Eval.eval_program *)
  |> Asteval.eval_prog

let pipeline_str s =
  s
  |> parse
  |> Asteval.eval_prog


(* let _ =
  if Array.length Sys.argv <> 2 then
    (Printf.eprintf "Usage: %s FILE\n" Sys.argv.(0); failwith "")
  else
    try pipeline Sys.argv.(1) with
    | Utils.Fatal_error -> exit 1 *)