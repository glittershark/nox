{
open Core
open Tokens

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
  | (whitespace | newline)+
    { token st lexbuf }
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
  | "''" (' '* '\n')?
    { open_delimiter st lexbuf ~length:2;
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
  | newline { token st lexbuf }
  | eof { EOF }
  | [^ '\r' '\n']+ { comment st lexbuf }

(* Block comments don't nest: the first "*/" ends the comment *)
and block_comment st = parse
  | "*/" { close_delimiter st; token st lexbuf }
  | newline { block_comment st lexbuf }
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
  | '\\' (newline as nl) { STRING_PART nl }
  (* Must come before the escape rule below, which matches "\\\000" equally long *)
  | '\\'? '\000' { null_byte () }
  (* Escaped backslash, quote, dollar sign, or any other character *)
  | '\\' (_ as c) { STRING_PART (String.of_char c) }
  (* "$${" is the literal text "$${" *)
  | "$$" { STRING_PART "$$" }
  | '$' { STRING_PART "$" }
  | newline as nl { STRING_PART nl }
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
    { IND_STRING_ESCAPE (String.of_char c) }
  | '$' { STRING_PART "$" }
  | '\'' { STRING_PART "'" }
  | ( [^ '$' '\'' '\000']
    | '$' [^ '{' '\'' '\000']
    | '\'' [^ '\'' '$' '\000'] )+ as s
    { STRING_PART s }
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
(* [next_token] handles the commonest input with the plain loops below before falling
   back to the rules above, which look up each character in ocamllex's tables. This
   matters because about half of nixpkgs' source is whitespace and comments. The loops
   give the same tokens as the rules, and leave anything they can't be sure of, like an
   error, to them. *)

(* Move the current position to [pos] *)
let[@inline] set_curr_pos (lexbuf : Lexing.lexbuf) pos =
  lexbuf.lex_curr_pos <- pos;
  lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with pos_cnum = lexbuf.lex_abs_pos + pos }

(* Make the [len] characters at the current position the current token *)
let advance (lexbuf : Lexing.lexbuf) len =
  lexbuf.lex_start_pos <- lexbuf.lex_curr_pos;
  lexbuf.lex_start_p <- lexbuf.lex_curr_p;
  set_curr_pos lexbuf (lexbuf.lex_curr_pos + len)

(* [advance], returning the token's characters *)
let take (lexbuf : Lexing.lexbuf) len =
  let pos = lexbuf.lex_curr_pos in
  advance lexbuf len;
  Bytes.To_string.sub lexbuf.lex_buffer ~pos ~len

(* Skip the whitespace and comments before a token in [token]'s mode. A block comment
   that's never closed is left for [token] to report. *)
let skip_whitespace_and_comments (lexbuf : Lexing.lexbuf) =
  let buf = lexbuf.lex_buffer in
  let len = lexbuf.lex_buffer_len in
  let rec whitespace pos =
    if pos >= len
    then pos
    else (
      match Bytes.unsafe_get buf pos with
      | ' ' | '\t' | '\n' | '\r' -> whitespace (pos + 1)
      | '#' -> line_comment (pos + 1)
      | '/' when pos + 1 < len && Char.equal (Bytes.unsafe_get buf (pos + 1)) '*' ->
        block_comment ~start:pos (pos + 2)
      | _ -> pos)
  and line_comment pos =
    if pos >= len
    then pos
    else (
      match Bytes.unsafe_get buf pos with
      | '\n' | '\r' -> whitespace pos
      | _ -> line_comment (pos + 1))
  and block_comment ~start pos =
    if pos + 1 >= len
    then start
    else if Char.equal (Bytes.unsafe_get buf pos) '*'
            && Char.equal (Bytes.unsafe_get buf (pos + 1)) '/'
    then whitespace (pos + 2)
    else block_comment ~start (pos + 1)
  in
  let pos = whitespace lexbuf.lex_curr_pos in
  (* Positions are allocated, so leave it alone if there's nothing to skip *)
  if pos <> lexbuf.lex_curr_pos then set_curr_pos lexbuf pos

(* Character classes, as bits of a byte per character, so a loop can test them with one
   load *)
let ident_start_char = 1
let ident_char = 2
let path_char = 4
let ident_and_path_char = 8
let plain_string_char = 16 (* Needs no special treatment in a string *)

let char_classes =
  String.init 256 ~f:(fun i ->
    let c = Char.of_int_exn i in
    let bit cls cond = if cond then cls else 0 in
    let both = Char.is_alphanum c || Char.(c = '_' || c = '-') in
    Char.of_int_exn
      (bit ident_start_char (Char.is_alpha c || Char.(c = '_'))
       lor bit ident_char (both || Char.(c = '\''))
       lor bit path_char (both || Char.(c = '.' || c = '+'))
       lor bit ident_and_path_char both
       lor bit
             plain_string_char
             (match c with
              | '"' | '\\' | '$' | '\r' | '\n' | '\000' -> false
              | _ -> true)))

let[@inline] has_class c cls =
  Char.to_int (String.unsafe_get char_classes (Char.to_int c)) land cls <> 0

(* The first position from [pos] whose character isn't in [cls] *)
let[@inline] skip_class (lexbuf : Lexing.lexbuf) pos cls =
  let buf = lexbuf.lex_buffer in
  let len = lexbuf.lex_buffer_len in
  let mutable i = pos in
  while i < len && has_class (Bytes.unsafe_get buf i) cls do
    i <- i + 1
  done;
  i

(* Whether the characters at [pos] are [s]. The buffer must have room for them. *)
let[@inline] is_at (lexbuf : Lexing.lexbuf) pos s =
  let len = String.length s in
  let mutable i = 0 in
  while
    i < len
    && Char.equal (Bytes.unsafe_get lexbuf.lex_buffer (pos + i)) (String.unsafe_get s i)
  do
    i <- i + 1
  done;
  i = len

(* An identifier or keyword in [token]'s mode, when the current character can start one *)
let ident_or_keyword st (lexbuf : Lexing.lexbuf) =
  let pos = lexbuf.lex_curr_pos in
  let common_end = skip_class lexbuf pos ident_and_path_char in
  let ident_end = skip_class lexbuf common_end ident_char in
  let path_end = skip_class lexbuf common_end path_char in
  if path_end < lexbuf.lex_buffer_len
     && Char.equal (Bytes.unsafe_get lexbuf.lex_buffer path_end) '/'
  then (* Possibly a path *)
    token st lexbuf
  else (
    let n = ident_end - pos in
    let is s = is_at lexbuf pos s in
    let keyword : token or_null =
      match n with
      | 2 ->
        if is "in"
        then This IN
        else if is "if"
        then This IF
        else if is "or"
        then This OR
        else Null
      | 3 -> if is "let" then This LET else if is "rec" then This REC else Null
      | 4 ->
        if is "then"
        then This THEN
        else if is "else"
        then This ELSE
        else if is "with"
        then This WITH
        else Null
      | 6 -> if is "assert" then This ASSERT else Null
      | 7 -> if is "inherit" then This INHERIT else Null
      | _ -> Null
    in
    match keyword with
    | This keyword ->
      advance lexbuf n;
      keyword
    | Null -> IDENT (take lexbuf n))

(* The end of the [STRING_PART] at [pos] in an indented string: the characters other than
   ['$'] and ['\''], or those followed by a character that doesn't make them special *)
let ind_string_part_end (lexbuf : Lexing.lexbuf) pos =
  let buf = lexbuf.lex_buffer in
  let len = lexbuf.lex_buffer_len in
  let rec go pos =
    if pos >= len
    then pos
    else (
      match Bytes.unsafe_get buf pos with
      | '\000' -> pos
      | ('$' | '\'') as c ->
        if pos + 1 >= len
        then pos
        else (
          match c, Bytes.unsafe_get buf (pos + 1) with
          | _, ('\'' | '\000') | '$', '{' | '\'', '$' -> pos
          | _ -> go (pos + 2))
      | _ -> go (pos + 1))
  in
  go pos

let next_token (st : State.t) (lexbuf : Lexing.lexbuf) =
  let pos = lexbuf.lex_curr_pos in
  match Vec.last st.modes with
  | This String ->
    (match skip_class lexbuf pos plain_string_char - pos with
     | 0 -> string_token st lexbuf
     | len -> STRING_PART (take lexbuf len))
  | This Ind_string ->
    (match ind_string_part_end lexbuf pos - pos with
     | 0 -> ind_string_token st lexbuf
     | len -> STRING_PART (take lexbuf len))
  | This (Path | Path_slash) -> path_token st lexbuf
  | Null | This (Brace | Interp) ->
    skip_whitespace_and_comments lexbuf;
    let pos = lexbuf.lex_curr_pos in
    if pos < lexbuf.lex_buffer_len
       && has_class (Bytes.unsafe_get lexbuf.lex_buffer pos) ident_start_char
    then ident_or_keyword st lexbuf
    else token st lexbuf
}
