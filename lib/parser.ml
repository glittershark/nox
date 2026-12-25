open! Core

(* [Lexing.from_string source], but without copying [source]. [Lexing] only writes to
   [lex_buffer] when refilling it, and this never refills. The positions of tokens start
   at [first_position]. *)
let lexbuf_of_string source ~first_position : Lexing.lexbuf =
  let lex_buffer = Bytes.unsafe_of_string_promise_no_mutation source in
  let start : Lexing.position =
    { pos_fname = ""; pos_lnum = 1; pos_bol = 0; pos_cnum = first_position }
  in
  { refill_buff = (fun lexbuf -> lexbuf.lex_eof_reached <- true)
  ; lex_buffer
  ; lex_buffer_len = Bytes.length lex_buffer
  ; lex_abs_pos = first_position
  ; lex_start_pos = 0
  ; lex_curr_pos = 0
  ; lex_last_pos = 0
  ; lex_last_action = 0
  ; lex_mem = [||]
  ; lex_eof_reached = true
  ; lex_start_p = start
  ; lex_curr_p = start
  }
;;

let do_parse_string ?file contents parse =
  let source = Location.Source.create ~file:(Or_null.of_option file) contents in
  let lexbuf =
    lexbuf_of_string contents ~first_position:(Location.Source.first_position source)
  in
  (* All of the lexer's state is in [lexbuf] and [state], which belong to this parse *)
  let state = Lexer.State.create () in
  (* The location of the token which was being lexed or parsed *)
  let error msg =
    Diagnostic.raise
      ~loc:
        (Location.of_positions
           ~start:lexbuf.lex_start_p.pos_cnum
           ~end_:lexbuf.lex_curr_p.pos_cnum)
      msg
  in
  try parse (Lexer.next_token state) lexbuf with
  | Lexer.LexError msg -> error msg
  | Lexer.LexError_at { message; start; length } ->
    Diagnostic.raise
      ~loc:(Location.of_positions ~start:start.pos_cnum ~end_:(start.pos_cnum + length))
      message
  | Menhir_parser_portable.Error ->
    (match Lexing.lexeme lexbuf with
     | "" -> error "syntax error, unexpected end of file"
     | token -> error ("syntax error, unexpected " ^ Diagnostic.quote token))
;;

let parse_string ?file contents =
  do_parse_string ?file contents Menhir_parser_portable.expr_eof
;;

let parse_file file =
  (* Read at the file's size, since [In_channel.read_all] reads into a growing buffer and
     then copies it *)
  let source =
    In_channel.with_file (File_path.Absolute.to_string file) ~f:(fun ic ->
      let buf = Bytes.create (Int64.to_int_exn (In_channel.length ic)) in
      In_channel.really_input_exn ic ~buf ~pos:0 ~len:(Bytes.length buf);
      Bytes.unsafe_to_string ~no_mutation_while_string_reachable:buf)
  in
  parse_string ~file source
;;

module Attr_path = struct
  let parse_string contents =
    do_parse_string contents Menhir_parser_portable.attr_path_eof
  ;;

  let arg_type = (Command.Arg_type.create [@mode portable]) parse_string
end
