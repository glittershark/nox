open! Core

(* [Lexing.from_string source], but without copying [source]. [Lexing] only writes to
   [lex_buffer] when refilling it, and this never refills. *)
let lexbuf_of_string source : Lexing.lexbuf =
  let lex_buffer = Bytes.unsafe_of_string_promise_no_mutation source in
  let start : Lexing.position =
    { pos_fname = ""; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 }
  in
  { refill_buff = (fun lexbuf -> lexbuf.lex_eof_reached <- true)
  ; lex_buffer
  ; lex_buffer_len = Bytes.length lex_buffer
  ; lex_abs_pos = 0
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

module type P = module type of Menhir_parser_portable.Make (struct
    let source = Location.Source.create ~file:Null ""
  end)

let do_parse_string ?file contents parse =
  let lexbuf = lexbuf_of_string contents in
  let source = Location.Source.create ~file:(Or_null.of_option file) contents in
  (* All of the lexer's state is in [lexbuf] and [state], which belong to this parse *)
  let state = Lexer.State.create () in
  let loc ~start ~end_ : Location.t = { source; start; end_ } in
  (* The location of the token which was being lexed or parsed *)
  let error msg =
    Diagnostic.raise
      ~loc:(loc ~start:lexbuf.lex_start_p.pos_cnum ~end_:lexbuf.lex_curr_p.pos_cnum)
      msg
  in
  let module Parser =
    Menhir_parser_portable.Make (struct
      let source = source
    end)
  in
  try parse (module Parser : P) (Lexer.next_token state) lexbuf with
  | Lexer.LexError msg -> error msg
  | Lexer.LexError_at { message; start; length } ->
    Diagnostic.raise
      ~loc:(loc ~start:start.pos_cnum ~end_:(start.pos_cnum + length))
      message
  | Parser.Error ->
    (match Lexing.lexeme lexbuf with
     | "" -> error "syntax error, unexpected end of file"
     | token -> error ("syntax error, unexpected " ^ Diagnostic.quote token))
;;

let parse_string ?file contents =
  do_parse_string ?file contents (fun (module Parser : P) -> Parser.expr_eof)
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
    do_parse_string contents (fun (module Parser : P) -> Parser.attr_path_eof)
  ;;

  let arg_type = (Command.Arg_type.create [@mode portable]) parse_string
end
