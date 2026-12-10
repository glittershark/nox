%token EOF LPAR RPAR LCURLY RCURLY LSQUARE RSQUARE LET IN SEMI COLN PLUS
%token MINUS IF THEN ELSE EQUAL DOT OR DOLLAR_CURLY WITH EQEQ NEQ
%token ANDAND OROR LE GT LEQ GEQ IMPL REC INHERIT QUESTION ELLIPSIS COMMA AT
%token STRING_START STRING_END UPDATE NOT MUL DIV CONCAT NEGATE BANG ASSERT
%token IND_STRING_START IND_STRING_END
%token <string> STRING_PART
%token <string> IND_STRING_ESCAPE
%token <string> IDENT
%token <string> PATH
%token PATH_END
%token <string> SEARCH_PATH
%token <int64> INT
%token <float> FLOAT

%right IMPL
%left OROR
%left ANDAND
%nonassoc EQEQ NEQ
%nonassoc LE GT LEQ GEQ
%right UPDATE
%left NOT
%left PLUS MINUS
%left MUL DIV
%right CONCAT
%nonassoc QUESTION
%nonassoc NEGATE

%start <Types.expr> expr_eof

%{
open! Core

let expr loc (desc : Types.expr_desc) : Types.expr =
  { desc; loc = Location.of_positions loc }

(* [${e}]. It's static (the same as [a]) if [e] is a string literal without
   interpolation, like [${"a"}]. Otherwise it's represented the same way as ["${e}"]. *)
let attr loc (name : Types.attr_name) : Types.attr =
  { name; loc = Location.of_positions loc }

let lam loc ~args_loc args body =
  expr loc (Lam { args; body; args_loc = Location.of_positions args_loc })
  |> Ast.uncurry_lambda

let dynamic_attr loc (e : Types.expr) : Types.attr =
  match e.desc with
  | String_lit { parts }
    when Iarray.for_all parts ~f:(function
           | (Lit _ : Types.string_part) -> true
           | Interp _ -> false) -> attr loc (String_attr parts)
  | _ -> attr loc (String_attr [: Interp e :])

let merge_parts (parts : Types.string_part list) =
  let rec merge (acc : Types.string_part list) (parts : Types.string_part list) =
    match acc, parts with
    | _, [] -> List.rev acc
    | Lit l1 :: acc, Lit l2 :: parts -> merge (Lit (l1 ^ l2) :: acc) parts
    | _, part :: parts -> merge (part :: acc) parts
  in
  merge [] parts

type ind_string_part =
  | Text of string
  (* The result of a [''\] escape, which is never treated as indentation or as
     a line break *)
  | Escaped of string
  | Ind_interp of Types.expr

(* Strip the common indentation from the lines of an indented string. [parts] must be chunked the way the nix lexer would chunk them, and not
   yet merged: whether a blank last line is dropped depends on it. *)
let strip_indentation (parts : ind_string_part list) : Types.string_part list =
  (* The minimum indentation of any line. Only spaces count as indentation, and
     lines that are entirely spaces don't count at all. *)
  let min_indent =
    let min_indent = ref Int.max_value in
    let at_start_of_line = ref true in
    let cur_indent = ref 0 in
    let end_indent () =
      at_start_of_line := false;
      min_indent := Int.min !min_indent !cur_indent
    in
    List.iter parts ~f:(function
      | Ind_interp _ | Escaped _ -> if !at_start_of_line then end_indent ()
      | Text s ->
        String.iter s ~f:(fun c ->
          if !at_start_of_line
          then (
            match c with
            | ' ' -> incr cur_indent
            | '\n' -> cur_indent := 0
            | _ -> end_indent ())
          else if Char.equal c '\n'
          then (
            at_start_of_line := true;
            cur_indent := 0)));
    !min_indent
  in
  let at_start_of_line = ref true in
  let dropped = ref 0 in
  let last = List.length parts - 1 in
  List.mapi parts ~f:(fun i part : Types.string_part ->
    match part with
    | Ind_interp _ | Escaped _ ->
      at_start_of_line := false;
      dropped := 0;
      (match part with
       | Ind_interp e -> Interp e
       | Escaped s | Text s -> Lit s)
    | Text s ->
      let buf = Buffer.create (String.length s) in
      String.iter s ~f:(fun c ->
        if !at_start_of_line
        then (
          match c with
          | ' ' ->
            if !dropped >= min_indent then Buffer.add_char buf c;
            incr dropped
          | '\n' ->
            dropped := 0;
            Buffer.add_char buf c
          | _ ->
            at_start_of_line := false;
            dropped := 0;
            Buffer.add_char buf c)
        else (
          Buffer.add_char buf c;
          if Char.equal c '\n' then at_start_of_line := true));
      let s = Buffer.contents buf in
      (* Drop the last line if it's only spaces *)
      let s =
        if i <> last
        then s
        else (
          match String.rindex s '\n' with
          | Some nl
            when String.for_all (String.drop_prefix s (nl + 1)) ~f:(Char.equal ' ') ->
            String.prefix s (nl + 1)
          | _ -> s)
      in
      Lit s)
  |> merge_parts
  |> List.filter ~f:(function
    | (Lit "" : Types.string_part) -> false
    | _ -> true)
%}


%%


literal:
  | i=INT { Value.Integer (Ox.I64.unbox i) }
  | f=FLOAT { Value.Float f }
  ;

expr_eof:
  | e=expr; EOF { e }
  ;

expr: e=expr_function { e } ;

expr_function:
  | a=ident c=COLN body=expr_function
    { lam $loc ~args_loc:($startpos, $endpos(c)) [: Plain a :] body }
  | f=formal_set c=COLN body=expr_function
    { lam $loc ~args_loc:($startpos, $endpos(c)) [: Formals f :] body }
  | as_=ident AT f=formal_set c=COLN body=expr_function
    { lam
        $loc
        ~args_loc:($startpos, $endpos(c))
        [: Formals { f with as_ = This as_} :]
        body
    }
  | f=formal_set AT as_=ident c=COLN body=expr_function
    { lam
        $loc
        ~args_loc:($startpos, $endpos(c))
        [: Formals { f with as_ = This as_} :]
        body
    }
  | ASSERT cond=expr SEMI body=expr_function
    { expr $loc (Assert { cond; body }) }
  | WITH attrs=expr SEMI body=expr_function
    { expr $loc (With { attrs; body }) }
  | LET bindings=let_binding+ IN body=expr_function
    { expr $loc (Let { bindings = Iarray.of_list bindings; body }) }
  | e=expr_if { e }
  ;

expr_if:
  | IF cond = expr THEN then_ = expr ELSE else_ = expr
    { expr $loc (If { cond; then_; else_ }) }
  | e=expr_op { e }
  ;

expr_op:
  | BANG rhs=expr_op %prec NOT { expr $loc (Not rhs) }
  | MINUS rhs=expr_op %prec NEGATE { expr $loc (Negate rhs) }
  | lhs=expr_op EQEQ rhs=expr_op
    { expr $loc (Bin_op { lhs; op = Eq; rhs }) }
  | lhs=expr_op NEQ rhs=expr_op
    { expr $loc (Bin_op { lhs; op = Neq; rhs }) }
  | lhs=expr_op LE rhs=expr_op
    { expr $loc (Bin_op { lhs; op = Less; rhs }) }
  | lhs=expr_op GT rhs=expr_op
    { expr $loc (Bin_op { lhs; op = Greater; rhs }) }
  | lhs=expr_op LEQ rhs=expr_op
    { expr $loc (Bin_op { lhs; op = Less_equal; rhs }) }
  | lhs=expr_op GEQ rhs=expr_op
    { expr $loc (Bin_op { lhs; op = Greater_equal; rhs }) }
  | lhs=expr_op ANDAND rhs=expr_op
    { expr $loc (Bin_op { lhs; op = And; rhs }) }
  | lhs=expr_op OROR rhs=expr_op
    { expr $loc (Bin_op { lhs; op = Or; rhs }) }
  | lhs=expr_op IMPL rhs=expr_op
    { expr $loc (Bin_op { lhs; op = Imply; rhs }) }
  | lhs=expr_op UPDATE rhs=expr_op
    { expr $loc (Bin_op { lhs; op = Update; rhs }) }
  | scrutinee=expr_op QUESTION ap=attr_path
    { expr $loc (Has_attr { scrutinee; attr_path = ap }) }
  | lhs=expr_op PLUS rhs=expr_op
    { expr $loc (Bin_op { lhs; op = Plus; rhs }) }
  | lhs=expr_op MINUS rhs=expr_op
    { expr $loc (Bin_op { lhs; op = Minus; rhs }) }
  | lhs=expr_op MUL rhs=expr_op
    { expr $loc (Bin_op { lhs; op = Mul; rhs }) }
  | lhs=expr_op DIV rhs=expr_op
    { expr $loc (Bin_op { lhs; op = Div; rhs }) }
  | lhs=expr_op CONCAT rhs=expr_op
    { expr $loc (Bin_op { lhs; op = Concat; rhs }) }
  | e=expr_app { e }
  ;

expr_app:
  | func=expr_select args=expr_select+
    { expr $loc (Apply { func; args = Iarray.of_list args }) }
  | e=expr_select { e }

expr_select:
  | source=expr_simple DOT path=attr_path
    { expr $loc (Select { source; path; default = Null }) }
  | source=expr_simple DOT path=attr_path OR default=expr_select
    { expr $loc (Select { source; path; default = This default }) }
  | e=expr_simple { e }

expr_simple:
  | i=ident { expr $loc (Ident i) }
  | l=literal { expr $loc (Lit l) }
  | parts=string_lit { expr $loc (String_lit { parts = Iarray.of_list parts }) }
  | IND_STRING_START parts=ind_string_part* IND_STRING_END
    { expr $loc (String_lit { parts = Iarray.of_list (strip_indentation parts) }) }
  | p=PATH parts=string_part* PATH_END
    { expr $loc (Path_lit { parts = Iarray.of_list (merge_parts (Lit p :: parts)) }) }
  (* <foo/bar> desugars to [__findFile __nixPath "foo/bar"]. Every node of
     the desugaring gets the location of the search path. *)
  | p=SEARCH_PATH
    { expr $loc
        (Apply
           { func = expr $loc (Ident (Ident.of_string "__findFile"))
           ; args =
               Iarray.of_list
                 [ expr $loc (Ident (Ident.of_string "__nixPath"))
                 ; expr $loc (Lit (String p))
                 ]
           }) }
  | LPAR e=expr RPAR { e }
  | LCURLY bindings=binding+ RCURLY
    { expr $loc (Attrset { attrs = (Iarray.of_list bindings); recursive = false }) }
  | LCURLY RCURLY
    { expr $loc (Attrset { attrs = [: :]; recursive = false }) }
  | REC LCURLY bindings=binding* RCURLY
    { expr $loc (Attrset { attrs = (Iarray.of_list bindings); recursive = true }) }
  | LSQUARE exprs=expr_select* RSQUARE
    { expr $loc (List (Iarray.of_list exprs)) }
  ;

attr:
  | i=attr_ident { attr $loc (Ident_attr i) }
  | parts=string_lit { attr $loc (String_attr (Iarray.of_list parts)) }
  ;

string_lit:
  | STRING_START parts=string_part* STRING_END { merge_parts parts }
  ;

string_part:
  | s=STRING_PART { (Lit s : Types.string_part) }
  | DOLLAR_CURLY e=expr RCURLY { (Interp e : Types.string_part) }
  ;

ind_string_part:
  | s=STRING_PART { Text s }
  | s=IND_STRING_ESCAPE { Escaped s }
  | DOLLAR_CURLY e=expr RCURLY { Ind_interp e }
  ;

binding:
  | a=attr_path EQUAL value=expr SEMI
    { Plain (a, value) }
  | i=inherit_ { i }
  ;

(* The first attribute of a [let] binding can't be dynamic *)
let_binding:
  | a=static_attr EQUAL value=expr SEMI
    { (Plain ([: a :], value) : Types.binding) }
  | a=static_attr DOT p=attr_path EQUAL value=expr SEMI
    { (Plain (Iarray.append [: a :] p, value) : Types.binding) }
  | i=inherit_ { i }
  ;

(* Inherited attributes can't be dynamic *)
inherit_:
  | INHERIT attrs=static_attr+ SEMI
    { (Inherit (Iarray.of_list attrs) : Types.binding) }
  | INHERIT LPAR from=expr RPAR attrs=static_attr+ SEMI
    { Inherit_from { from; attrs = Iarray.of_list attrs } }
  ;

(* An attribute whose name doesn't depend on evaluation. That includes
   [${"a"}], when the interpolated expression is a string literal. *)
static_attr:
  | i=attr_ident { attr $loc (Ident_attr i) }
  | s=plain_string { attr $loc (String_attr (Iarray.of_list s)) }
  | DOLLAR_CURLY s=static_string RCURLY { attr $loc (String_attr (Iarray.of_list s)) }
  ;

(* A string literal without interpolation *)
static_string:
  | s=plain_string { s }
  | IND_STRING_START parts=static_ind_string_part* IND_STRING_END
    { strip_indentation parts }
  | LPAR s=static_string RPAR { s }
  ;

plain_string:
  | STRING_START parts=STRING_PART* STRING_END
    { merge_parts (List.map parts ~f:(fun s : Types.string_part -> Lit s)) }
  ;

static_ind_string_part:
  | s=STRING_PART { Text s }
  | s=IND_STRING_ESCAPE { Escaped s }
  ;

attr_path:
  p=attr_path_aux { Vec.to_iarray p }

(* An attribute in an attribute path, which unlike in [inherit] can be dynamic *)
attr_path_elem:
  | a=attr { a }
  | DOLLAR_CURLY e=expr RCURLY { dynamic_attr $loc e }
  ;

attr_path_aux:
  | p=attr_path_aux DOT a=attr_path_elem
    {
      Vec.push_back p a;
      p
    }
  | a=attr_path_elem
    {
      let p = Vec.create () in
      Vec.push_back p a;
      p
    }

formal_set:
  | LCURLY f=formals COMMA ELLIPSIS RCURLY
    { { formals = Vec.to_iarray f; ellipsis = true; as_ = Null } }
  | LCURLY ELLIPSIS RCURLY
    { { formals = [: :]; ellipsis = true; as_ = Null } }
  | LCURLY f=formals COMMA? RCURLY
    { { formals = Vec.to_iarray f; ellipsis = false; as_ = Null } }
  | LCURLY RCURLY
    { { Ast.formals = [: :]; ellipsis = false; as_ = Null } }

formals:
  | accu=formals COMMA f=formal { Vec.push_back accu f; accu }
  | f=formal { let accu = Vec.create () in Vec.push_back accu f; accu }

formal:
  | name=ident { { name; default = Null } }
  | name=ident QUESTION default=expr { { name; default = This default } }

ident: i=IDENT { Ident.of_string i }

(* [or] is a keyword, but it can still be an attribute name, as in [{ or = 1; }], [x.or]
   and [inherit or;]. It can't be used as a variable or a function argument. *)
attr_ident:
  | i=ident { i }
  | OR { Ident.of_string "or" }
  ;

%%
