{
open Core
open Menhir_parser

exception LexError of string

let[@inline] failwith msg = raise (LexError msg)

let[@inline] illegal c =
  failwith (Printf.sprintf "[lexer] unexpected character: '%c" c)

(* Lexer modes. Nix strings can contain [${ expr }] interpolations, so the
   lexer has to switch between lexing string contents and lexing code. We keep
   a stack of modes; the top of the stack determines which rule [next_token]
   dispatches to. *)
type mode =
  | Brace
  | Interp
  | String

let modes : mode Vec.t = Vec.create ()
let push mode = Vec.push_back_imm modes mode
let pop () = Vec.pop_back_unit_imm_exn modes

}

let whitespace = ' ' | '\t'
let newline = "\r\n" | '\r' | '\n'
let ident_start_char = [
  'A'-'Z'
  'a'-'z'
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

rule token = parse
  | eof { EOF }
  | whitespace+
    { token lexbuf }
  | newline
    { Lexing.new_line lexbuf; token lexbuf }
  | '(' { LPAR }
  | ')' { RPAR }
  | '{' { push Brace; LCURLY }
  | '}' { pop (); RCURLY }
  | '[' { LSQUARE }
  | ']' { RSQUARE }
  | ';' { SEMI }
  | ':' { COLN }
  | '+' { PLUS }
  | '-' { MINUS }
  | '=' { EQUAL }
  | '.' { DOT }
  | "==" { EQEQ }
  | "!=" { NEQ }
  | "&&" { ANDAND }
  | "||" { OROR }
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

  | _ as chr { illegal chr }

and comment = parse
  | newline { Lexing.new_line lexbuf; token lexbuf }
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
  (* Escaped backslash, quote, dollar sign, or any other character *)
  | '\\' (_ as c) { STRING_PART (String.of_char c) }
  (* In nix, "$${" is the literal text "$${" *)
  | "$$" { STRING_PART "$$" }
  | '$' { STRING_PART "$" }
  | newline as nl { Lexing.new_line lexbuf; STRING_PART nl }
  | [^ '"' '\\' '$' '\r' '\n']+ as s { STRING_PART s }
  | eof { failwith "Unterminated string" }

{
let next_token lexbuf =
  (* Nothing consumed yet means this is a fresh lexbuf, so discard any modes
     left over from a previous parse that failed partway through. *)
  if lexbuf.Lexing.lex_abs_pos + lexbuf.lex_curr_pos = 0 then Vec.clear modes;
  match Vec.last modes with
  | This String -> string_token lexbuf
  | Null | This (Brace | Interp) -> token lexbuf
}

