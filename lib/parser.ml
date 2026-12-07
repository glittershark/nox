open! Core

exception Error of string

(* Print just the message, which is already formatted for display *)
let () =
  Stdlib.Printexc.Safe.register_printer (function
    | Error message -> Some message
    | _ -> None)
;;

(* Format an error in the style of the OCaml compiler:

   {v
   File "foo.nix", line 2, characters 4-6:
   2 |   x ]]
           ^^
   Error: [parser] unexpected token
   v} *)
let format_error ~file ~source ~(start : Lexing.position) ~(end_ : Lexing.position) msg =
  let start_char = start.pos_cnum - start.pos_bol in
  let end_char = end_.pos_cnum - end_.pos_bol in
  let one_line = start.pos_lnum = end_.pos_lnum in
  let location =
    let lines =
      if one_line
      then [%string "ine %{start.pos_lnum#Int}"]
      else [%string "ines %{start.pos_lnum#Int}-%{end_.pos_lnum#Int}"]
    in
    let chars = [%string "characters %{start_char#Int}-%{end_char#Int}:"] in
    if String.is_empty file
    then [%string "L%{lines}, %{chars}"]
    else [%string {|File "%{file}", l%{lines}, %{chars}|}]
  in
  let snippet =
    if (not one_line) || start_char = end_char
    then ""
    else (
      let line_end =
        match String.index_from source start.pos_bol '\n' with
        | Some i -> i
        | None -> String.length source
      in
      let line = String.sub source ~pos:start.pos_bol ~len:(line_end - start.pos_bol) in
      let prefix = [%string "%{start.pos_lnum#Int} | "] in
      let padding = String.make (String.length prefix + start_char) ' ' in
      let carets = String.make (end_char - start_char) '^' in
      [%string "%{prefix}%{line}\n%{padding}%{carets}\n"])
  in
  [%string "%{location}\n%{snippet}Error: %{msg}\n"]
;;

let parse_string ?file source =
  let lexbuf = Lexing.from_string source in
  (* So that the locations in the AST carry the file name. [Location.of_positions] relies
     on it coming from [File_path.Absolute.to_string]. *)
  let file = Option.value_map file ~default:"" ~f:File_path.Absolute.to_string in
  Lexing.set_filename lexbuf file;
  (* All of the lexer's state is in [lexbuf] and [state], which belong to this parse *)
  let state = Lexer.State.create () in
  let error msg =
    raise
      (Error
         (format_error
            ~file
            ~source
            ~start:lexbuf.lex_start_p
            ~end_:lexbuf.lex_curr_p
            msg))
  in
  try Menhir_parser_portable.expr_eof (Lexer.next_token state) lexbuf with
  | Lexer.LexError msg -> error msg
  | Menhir_parser_portable.Error -> error "[parser] unexpected token"
;;

let parse_file file =
  parse_string ~file (In_channel.read_all (File_path.Absolute.to_string file))
;;
