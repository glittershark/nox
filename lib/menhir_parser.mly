%token EOF LPAR RPAR LCURLY RCURLY LSQUARE RSQUARE LET IN SEMI COLN NULL PLUS 
%token MINUS IF THEN ELSE TRUE FALSE EQUAL DOT OR DOLLAR_CURLY WITH EQEQ NEQ
%token ANDAND OROR REC INHERIT QUESTION ELLIPSIS COMMA AT
%token STRING_START STRING_END
%token <string> STRING_PART
%token <string> IDENT
%token <string> PATH
%token PATH_END
%token <string> SEARCH_PATH
%token <int> INT
%token <float> FLOAT

%left OROR
%left ANDAND
%nonassoc EQEQ NEQ
%left PLUS MINUS

%start <Types.expr> expr_eof

%{
open! Core

let merge_parts (parts : Types.string_part list) =
  let rec merge (acc : Types.string_part list) (parts : Types.string_part list) =
    match acc, parts with
    | _, [] -> List.rev acc
    | Lit l1 :: acc, Lit l2 :: parts -> merge (Lit (l1 ^ l2) :: acc) parts
    | _, part :: parts -> merge (part :: acc) parts
  in
  merge [] parts
%}


%%


literal:
  | NULL { Value.Null }
  | TRUE { Value.Bool true }
  | FALSE { Value.Bool false }
  | i=INT { Value.Integer i }
  | f=FLOAT { Value.Float f }
  ;

expr_eof:
  | e=expr; EOF { e }
  ;

expr: e=expr_function { e } ;

expr_function:
  | a=ident COLN body=expr_function
    { { desc = Lam { args = [: Plain a :]; body } } |> Ast.uncurry_lambda }
  | f=formal_set COLN body=expr_function
    { { desc = Lam { args = [: Formals f :]; body } } |> Ast.uncurry_lambda }
  | as_=ident AT f=formal_set COLN body=expr_function
    { { desc = Lam { args = [: Formals { f with as_ = This as_} :]; body } }
      |> Ast.uncurry_lambda
    }
  | f=formal_set AT as_=ident COLN body=expr_function
    { { desc = Lam { args = [: Formals { f with as_ = This as_} :]; body } }
      |> Ast.uncurry_lambda
    }
  | WITH attrs=expr SEMI body=expr_function
    { { desc = With { attrs; body } } }
  | LET bindings=binding+ IN body=expr_function
    { { desc = Let { bindings = Iarray.of_list bindings; body } } }
  | e=expr_if { e }
  ;

expr_if:
  | IF cond = expr THEN then_ = expr ELSE else_ = expr
    { { desc = If { cond; then_; else_ } } }
  | e=expr_op { e }
  ;

expr_op:
  | lhs=expr_op EQEQ rhs=expr_op
    { { Ast.desc = Bin_op { lhs; op = Eq; rhs } } }
  | lhs=expr_op NEQ rhs=expr_op
    { { Ast.desc = Bin_op { lhs; op = Neq; rhs } } }
  | lhs=expr_op ANDAND rhs=expr_op
    { { Ast.desc = Bin_op { lhs; op = And; rhs } } }
  | lhs=expr_op OROR rhs=expr_op
    { { Ast.desc = Bin_op { lhs; op = Or; rhs } } }
  | lhs=expr_op PLUS rhs=expr_op
    { { Ast.desc = Bin_op { lhs; op = Plus; rhs } } }
  | lhs=expr_op MINUS rhs=expr_op
    { { Ast.desc = Bin_op { lhs; op = Minus; rhs } } }
  | e=expr_app { e }
  ;

expr_app:
  | func=expr_select args=expr_select+
    { { Ast.desc = Apply { func; args = Iarray.of_list args } } }
  | e=expr_select { e }

expr_select:
  | source=expr_simple DOT path=attr_path
    { { Ast.desc = Select { source; path; default = Null } } }
  | source=expr_simple DOT path=attr_path OR default=expr_select
    { { Ast.desc = Select { source; path; default = This default } } }
  | e=expr_simple { e }

expr_simple:
  | i=ident { { Ast.desc = Ident i } }
  | l=literal { { Ast.desc = Lit l } }
  | parts=string_lit { { Ast.desc = String_lit { parts = Iarray.of_list parts } } }
  | p=PATH parts=string_part* PATH_END
    { { Ast.desc =
          Path_lit { parts = Iarray.of_list (merge_parts (Lit p :: parts)) } } }
  (* As in nix, <foo/bar> desugars to [__findFile __nixPath "foo/bar"] *)
  | p=SEARCH_PATH
    { { Ast.desc =
          Apply
            { func = { desc = Ident (Ident.of_string "__findFile") }
            ; args =
                Iarray.of_list
                  [ { Ast.desc = Ident (Ident.of_string "__nixPath") }
                  ; { desc = Lit (String p) }
                  ]
            } } }
  | LPAR e=expr RPAR { e }
  | LCURLY bindings=binding+ RCURLY
    { { Ast.desc = Attrset { attrs = (Iarray.of_list bindings); recursive = false } } }
  | LCURLY RCURLY
    { { Ast.desc = Attrset { attrs = [: :]; recursive = false } } }
  | REC LCURLY bindings=binding* RCURLY
    { { Ast.desc = Attrset { attrs = (Iarray.of_list bindings); recursive = true } } }
  | LSQUARE exprs=expr_select* RSQUARE
    { { Ast.desc = List (Iarray.of_list exprs) } }
  ;

attr:
  | i=ident { Ident_attr i }
  | parts=string_lit
    { match (parts : Types.string_part list) with
      | [] -> String_attr ""
      | [ Lit s ] -> String_attr s
      | _ ->
        (* TODO: dynamic attribute names *)
        failwith "Interpolated attribute names are not yet supported" }
  ;

string_lit:
  | STRING_START parts=string_part* STRING_END { merge_parts parts }
  ;

string_part:
  | s=STRING_PART { (Lit s : Types.string_part) }
  | DOLLAR_CURLY e=expr RCURLY { (Interp e : Types.string_part) }
  ;

binding:
  | a=attr_path EQUAL value=expr SEMI
    { Plain (a, value) }
  | INHERIT attrs=attr+ SEMI
    { Inherit (Iarray.of_list attrs) }
  | INHERIT LPAR from=expr RPAR attrs=attr+ SEMI
    { Inherit_from { from; attrs = Iarray.of_list attrs } }
  ;

attr_path:
  p=attr_path_aux { Vec.to_iarray p }

attr_path_aux:
  | p=attr_path_aux DOT a=attr
    {
      Vec.push_back p a;
      p
    }
  | a=attr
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

%%
