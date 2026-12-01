{
open Core
open Menhir_parser

exception LexError of string

let[@inline] failwith msg = raise (LexError msg)

let[@inline] illegal c =
  failwith (Printf.sprintf "[lexer] unexpected character: '%c" c)

(* Lexer modes. Nix paths and strings can contain [${ expr }] interpolations, so
   the lexer has to switch between lexing string contents and lexing code. We
   keep a stack of modes; the top of the stack determines which rule
   [next_token] dispatches to. *)
type mode =
  | Brace
  | Interp
  | String
  | Path
  | Path_slash

let modes : mode Vec.t = Vec.create ()
let push mode = Vec.push_back_imm modes mode
let pop () = Vec.pop_back_unit_imm_exn modes

let path_mode_after s =
  if String.is_suffix s ~suffix:"/"
  then Path_slash
  else Path

let end_path () =
  match Vec.last modes with
  | This Path_slash -> failwith "path has a trailing slash"
  | _ -> pop (); PATH_END

(* Un-consume the last [n] characters of the current match, which must not
   contain a newline (ocamllex has no equivalent of flex's [yyless]) *)
let unread lexbuf n =
  lexbuf.Lexing.lex_curr_pos <- lexbuf.Lexing.lex_curr_pos - n;
  lexbuf.lex_curr_p <-
    { lexbuf.lex_curr_p with pos_cnum = lexbuf.lex_curr_p.pos_cnum - n }

}

let whitespace = ' ' | '\t'
let newline = "\r\n" | '\r' | '\n'
let ident_start_char = [
  'A'-'Z'
  'a'-'z'
  '_'
  '\''
]
let ident_char = ident_start_char | [ '0'-'9' '_' '-']
let ident = ident_start_char ident_char*

let decimal_literal =
  '-'? ['0'-'9'] ['0'-'9']*
let float_literal =
  '-'? ['0'-'9'] ['0'-'9']*
  ('.' ['0'-'9']* )
  (['e' 'E'] ['+' '-']? ['0'-'9'] ['0'-'9' '_']* )?

let int_literal =
  decimal_literal

let path_char = ['a'-'z' 'A'-'Z' '0'-'9' '.' '_' '-' '+']
let path = path_char* ('/' path_char+)+ '/'?
let path_seg = path_char* '/'
let search_path = '<' path_char+ ('/' path_char+)* '>'

rule token = parse
  | eof { EOF }
  | whitespace+
    { token lexbuf }
  | newline
    { Lexing.new_line lexbuf; token lexbuf }
  | '#' { comment lexbuf }
  | '(' { LPAR }
  | ')' { RPAR }
  | '{' { push Brace; LCURLY }
  | '}' { pop (); RCURLY }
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
  | "null" { NULL }
  | "true" { TRUE }
  | "false" { FALSE }
  | "or" { OR }
  | "with" { WITH }
  | "rec" { REC }
  | "inherit" { INHERIT }
  | "assert" { ASSERT }

  | '"' { push String; STRING_START }

  | float_literal as fl
    { try
        FLOAT (float_of_string fl)
      with Failure _ ->
        failwith "Float literal overflow"
    }  
  | int_literal as il
    { try
        INT (int_of_string il)
      with Failure _ ->
        failwith "Integer literal overflow"
    }
  | ident as id { IDENT id }

  (* Must come after the rules for literals and identifiers: those never
     contain a '/', so any input that matches [path] produces a strictly longer
     match and is lexed as a path regardless of rule order. *)
  | path as p { push (path_mode_after p); PATH p }
  (* Only a path if followed by an interpolation. Leave the "${" to be lexed
     in [Path_slash] mode. *)
  | (path_seg as p) "${" { unread lexbuf 2; push Path_slash; PATH p }
  | search_path as p
    { SEARCH_PATH (String.sub p ~pos:1 ~len:(String.length p - 2)) }

  | _ as chr { illegal chr }

and comment = parse
  | newline { Lexing.new_line lexbuf; token lexbuf }
  | eof { EOF }
  | _ { comment lexbuf }

(* String contents. Each call returns one [STRING_PART] chunk (the parser
   merges adjacent chunks) or a delimiter token. *)
and string_token = parse
  | '"' { pop (); STRING_END }
  | "${" { push Interp; DOLLAR_CURLY }
  | "\\n" { STRING_PART "\n" }
  | "\\r" { STRING_PART "\r" }
  | "\\t" { STRING_PART "\t" }
  | '\\' (newline as nl) { Lexing.new_line lexbuf; STRING_PART nl }
  (* Must come before the escape rule below, which matches "\\\000" equally long *)
  | '\\'? '\000'
    { failwith
        "input string cannot be represented as Nix string because it contains null bytes"
    }
  (* Escaped backslash, quote, dollar sign, or any other character *)
  | '\\' (_ as c) { STRING_PART (String.of_char c) }
  (* In nix, "$${" is the literal text "$${" *)
  | "$$" { STRING_PART "$$" }
  | '$' { STRING_PART "$" }
  | newline as nl { Lexing.new_line lexbuf; STRING_PART nl }
  | [^ '"' '\\' '$' '\r' '\n' '\000']+ as s { STRING_PART s }
  | eof { failwith "Unterminated string" }

(* The rest of a path, after the initial [PATH] token *)
and path_token = parse
  | "${" { pop (); push Path; push Interp; DOLLAR_CURLY }
  | path | path_seg | path_char+ as s
    { pop (); push (path_mode_after s); STRING_PART s }
  (* Anything else ends the path, and is not part of it *)
  | _ { unread lexbuf 1; end_path () }
  | eof { end_path () }

{
let next_token lexbuf =
  (* Nothing consumed yet means this is a fresh lexbuf, so discard any modes
     left over from a previous parse that failed partway through. *)
  if lexbuf.Lexing.lex_abs_pos + lexbuf.lex_curr_pos = 0 then Vec.clear modes;
  match Vec.last modes with
  | This String -> string_token lexbuf
  | This (Path | Path_slash) -> path_token lexbuf
  | Null | This (Brace | Interp) -> token lexbuf
}

