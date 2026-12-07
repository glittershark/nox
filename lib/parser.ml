open! Core

let parse_string ?file source =
  let lexbuf = Lexing.from_string source in
  (* So that the locations in the AST carry the file name. [Location.of_positions] relies
     on it coming from [File_path.Absolute.to_string]. *)
  let file = Option.value_map file ~default:"" ~f:File_path.Absolute.to_string in
  Lexing.set_filename lexbuf file;
  (* All of the lexer's state is in [lexbuf] and [state], which belong to this parse *)
  let state = Lexer.State.create () in
  (* The location of the token which was being lexed or parsed *)
  let error msg =
    Diagnostic.raise
      ~loc:(Location.of_positions (lexbuf.lex_start_p, lexbuf.lex_curr_p))
      msg
  in
  try Menhir_parser_portable.expr_eof (Lexer.next_token state) lexbuf with
  | Lexer.LexError msg -> error msg
  | Lexer.LexError_at { message; start; length } ->
    let end_ = { start with pos_cnum = start.pos_cnum + length } in
    Diagnostic.raise ~loc:(Location.of_positions (start, end_)) message
  | Menhir_parser_portable.Error ->
    (match Lexing.lexeme lexbuf with
     | "" -> error "syntax error, unexpected end of file"
     | token ->
       (* Messages are a single line *)
       let token =
         String.concat_map token ~f:(function
           | '\n' -> "\\n"
           | '\r' -> "\\r"
           | c -> String.of_char c)
       in
       error [%string "syntax error, unexpected '%{token}'"])
;;

let parse_file file =
  parse_string ~file (In_channel.read_all (File_path.Absolute.to_string file))
;;
