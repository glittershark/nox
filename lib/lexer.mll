{
open Core
open Menhir_parser_portable

exception LexError of string

(* An error about a construct that starts at [start], like a string that's never
   terminated, rather than about the current token *)
exception LexError_at of { message : string; start : Lexing.position; length : int }

let[@inline] failwith msg = raise (LexError msg)

let[@inline] illegal c =
  failwith (Printf.sprintf "unexpected character '%c'" c)

(* Lexer modes. Nix paths and strings can contain [${ expr }] interpolations, so
   the lexer has to switch between lexing string contents and lexing code. We
   keep a stack of modes; the top of the stack determines which rule
   [next_token] dispatches to. The stack belongs to a single parse, so that
   several parses can run at once. *)
type mode =
  | Brace
  | Interp
  | String
  | Ind_string
  | Path
  | Path_slash

module State = struct
  type t =
    { modes : mode Vec.t
    ; mutable openers : (Lexing.position * int) list
    (** The positions and lengths of the delimiters that opened the strings and
        comments that we're in, innermost first, for errors if they're never
        closed *)
    }

  let create () = { modes = Vec.create (); openers = [] }
end

(* Record that the current token, of [length] characters, opens a string or a comment *)
let open_delimiter (st : State.t) lexbuf ~length =
  st.openers <- (lexbuf.Lexing.lex_start_p, length) :: st.openers

let close_delimiter (st : State.t) =
  match st.openers with
  | [] -> ()
  | _ :: openers -> st.openers <- openers

(* Raise an error about the innermost string or comment never being closed *)
let unterminated (st : State.t) message =
  match st.openers with
  | (start, length) :: _ -> raise (LexError_at { message; start; length })
  | [] -> failwith message

let push (st : State.t) mode = Vec.push_back_imm st.modes mode
let pop (st : State.t) = Vec.pop_back_unit_imm_exn st.modes

let path_mode_after s =
  if String.is_suffix s ~suffix:"/"
  then Path_slash
  else Path

let end_path (st : State.t) =
  match Vec.last st.modes with
  | This Path_slash -> failwith "path has a trailing slash"
  | _ -> pop st; PATH_END

(* Un-consume the last [n] characters of the current match, which must not
   contain a newline (ocamllex has no equivalent of flex's [yyless]) *)
let unread lexbuf n =
  lexbuf.Lexing.lex_curr_pos <- lexbuf.Lexing.lex_curr_pos - n;
  lexbuf.lex_curr_p <-
    { lexbuf.lex_curr_p with pos_cnum = lexbuf.lex_curr_p.pos_cnum - n }


(* Record the newlines in the current match [s], for a token that can span
   several lines *)
let new_lines lexbuf s =
  let start = lexbuf.Lexing.lex_start_p.pos_cnum in
  String.iteri s ~f:(fun i c ->
    if Char.equal c '\n'
    then
      lexbuf.lex_curr_p <-
        { lexbuf.lex_curr_p with
          pos_lnum = lexbuf.lex_curr_p.pos_lnum + 1
        ; pos_bol = start + i + 1
        })

let null_byte () =
  failwith
    "input string cannot be represented as Nix string because it contains null bytes"
}

let whitespace = ' ' | '\t'
let newline = "\r\n" | '\r' | '\n'
let ident_start_char = [
  'A'-'Z'
  'a'-'z'
  '_'
]
let ident_char = ident_start_char | [ '0'-'9' '_' '-' '\'']
(* An identifier can start with a single quote, but not with two: that's the
   start of an indented string. *)
let ident =
  ident_start_char ident_char*
  | '\'' ((ident_start_char | [ '0'-'9' '-']) ident_char*)?

(* There are no negative literals: [-] is always an operator. *)
let decimal_literal =
  ['0'-'9']+
let float_literal =
  (['1'-'9'] ['0'-'9']* '.' ['0'-'9']* | '0'? '.' ['0'-'9']+)
  (['e' 'E'] ['+' '-']? ['0'-'9']+)?

let int_literal =
  decimal_literal

let path_char = ['a'-'z' 'A'-'Z' '0'-'9' '.' '_' '-' '+']
let path = path_char* ('/' path_char+)+ '/'?
let path_seg = path_char* '/'
let search_path = '<' path_char+ ('/' path_char+)* '>'

rule token st = parse
  | eof { EOF }
  | whitespace+
    { token st lexbuf }
  | newline
    { Lexing.new_line lexbuf; token st lexbuf }
  | '#' { comment st lexbuf }
  | "/*" { open_delimiter st lexbuf ~length:2; block_comment st lexbuf }
  | '(' { LPAR }
  | ')' { RPAR }
  | '{' { push st Brace; LCURLY }
  | '}' { pop st; RCURLY }
  (* A dynamic attribute, like [x.${y}] *)
  | "${" { push st Interp; DOLLAR_CURLY }
  | '[' { LSQUARE }
  | ']' { RSQUARE }
  | ';' { SEMI }
  | ',' { COMMA }
  | ':' { COLN }
  | '+' { PLUS }
  | '-' { MINUS }
  | '*' { MUL }
  | '/' { DIV }
  | '=' { EQUAL }
  | '.' { DOT }
  | '!' { BANG }
  | "==" { EQEQ }
  | "!=" { NEQ }
  | "<" { LE }
  | ">" { GT }
  | "<=" { LEQ }
  | ">=" { GEQ }
  | "&&" { ANDAND }
  | "||" { OROR }
  | "++" { CONCAT }
  | "//" { UPDATE }
  | "->" { IMPL }
  | "?" { QUESTION }
  | "..." { ELLIPSIS }
  | "@" { AT }
  | "let" { LET }
  | "in" { IN }
  | "if" { IF }
  | "then" { THEN }
  | "else" { ELSE }
  | "or" { OR }
  | "with" { WITH }
  | "rec" { REC }
  | "inherit" { INHERIT }
  | "assert" { ASSERT }

  | '"' { open_delimiter st lexbuf ~length:1; push st String; STRING_START }
  (* If the first line of an indented string is blank, it's not part of the
     string *)
  | "''" (' '* '\n')? as s
    { open_delimiter st lexbuf ~length:2;
      new_lines lexbuf s;
      push st Ind_string;
      IND_STRING_START
    }

  | float_literal as fl
    { try
        FLOAT (float_of_string fl)
      with Failure _ ->
        failwith "float literal overflow"
    }  
  | int_literal as il
    { try
        INT (Int64.of_string il)
      with Failure _ ->
        failwith "integer literal overflow"
    }
  | ident as id { IDENT id }

  (* Must come after the rules for literals and identifiers: those never
     contain a '/', so any input that matches [path] produces a strictly longer
     match and is lexed as a path regardless of rule order. *)
  | path as p { push st (path_mode_after p); PATH p }
  (* Only a path if followed by an interpolation. Leave the "${" to be lexed
     in [Path_slash] mode. *)
  | (path_seg as p) "${" { unread lexbuf 2; push st Path_slash; PATH p }
  | search_path as p
    { SEARCH_PATH (String.sub p ~pos:1 ~len:(String.length p - 2)) }

  | _ as chr { illegal chr }

and comment st = parse
  | newline { Lexing.new_line lexbuf; token st lexbuf }
  | eof { EOF }
  | [^ '\r' '\n']+ { comment st lexbuf }

(* Block comments don't nest: the first "*/" ends the comment *)
and block_comment st = parse
  | "*/" { close_delimiter st; token st lexbuf }
  | newline { Lexing.new_line lexbuf; block_comment st lexbuf }
  | eof { unterminated st "unterminated block comment" }
  | [^ '*' '\r' '\n']+ | '*' { block_comment st lexbuf }

(* String contents. Each call returns one [STRING_PART] chunk (the parser
   merges adjacent chunks) or a delimiter token. *)
and string_token st = parse
  | '"' { close_delimiter st; pop st; STRING_END }
  | "${" { push st Interp; DOLLAR_CURLY }
  | "\\n" { STRING_PART "\n" }
  | "\\r" { STRING_PART "\r" }
  | "\\t" { STRING_PART "\t" }
  | '\\' (newline as nl) { Lexing.new_line lexbuf; STRING_PART nl }
  (* Must come before the escape rule below, which matches "\\\000" equally long *)
  | '\\'? '\000' { null_byte () }
  (* Escaped backslash, quote, dollar sign, or any other character *)
  | '\\' (_ as c) { STRING_PART (String.of_char c) }
  (* "$${" is the literal text "$${" *)
  | "$$" { STRING_PART "$$" }
  | '$' { STRING_PART "$" }
  | newline as nl { Lexing.new_line lexbuf; STRING_PART nl }
  | [^ '"' '\\' '$' '\r' '\n' '\000']+ as s { STRING_PART s }
  | eof { unterminated st "unterminated string" }

(* The contents of an indented string. The chunks returned here have to match
   the tokens of the nix lexer, since the parser's indentation stripping
   depends on where the chunk boundaries are, and on which chunks came from
   [''\] escapes. *)
and ind_string_token st = parse
  | "''" { close_delimiter st; pop st; IND_STRING_END }
  | "${" { push st Interp; DOLLAR_CURLY }
  | "'''" { STRING_PART "''" }
  | "''$" { STRING_PART "$" }
  | "''\\n" { IND_STRING_ESCAPE "\n" }
  | "''\\r" { IND_STRING_ESCAPE "\r" }
  | "''\\t" { IND_STRING_ESCAPE "\t" }
  | ("''\\")? '\000' { null_byte () }
  | "''\\" (_ as c)
    { if Char.equal c '\n' then Lexing.new_line lexbuf;
      IND_STRING_ESCAPE (String.of_char c)
    }
  | '$' { STRING_PART "$" }
  | '\'' { STRING_PART "'" }
  | ( [^ '$' '\'' '\000']
    | '$' [^ '{' '\'' '\000']
    | '\'' [^ '\'' '$' '\000'] )+ as s
    { new_lines lexbuf s; STRING_PART s }
  | eof { unterminated st "unterminated indented string" }

(* The rest of a path, after the initial [PATH] token *)
and path_token st = parse
  | "${" { pop st; push st Path; push st Interp; DOLLAR_CURLY }
  | path | path_seg | path_char+ as s
    { pop st; push st (path_mode_after s); STRING_PART s }
  (* Anything else ends the path, and is not part of it *)
  | _ { unread lexbuf 1; end_path st }
  | eof { end_path st }

{
let next_token (st : State.t) lexbuf =
  match Vec.last st.modes with
  | This String -> string_token st lexbuf
  | This Ind_string -> ind_string_token st lexbuf
  | This (Path | Path_slash) -> path_token st lexbuf
  | Null | This (Brace | Interp) -> token st lexbuf
}
