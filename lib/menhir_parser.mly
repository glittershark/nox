%token EOF LPAR RPAR LCURLY RCURLY LSQUARE RSQUARE LET IN SEMI COLN NULL PLUS 
%token MINUS IF THEN ELSE TRUE FALSE EQUAL DOT OR DOLLAR_CURLY WITH EQEQ NEQ
%token ANDAND OROR
%token STRING_START STRING_END
%token <string> STRING_PART
%token <string> IDENT
%token <int> INT
%token <float> FLOAT

%left OROR
%left ANDAND
%left PLUS MINUS
%nonassoc EQEQ NEQ

%start <Types.expr> expr_eof

%{
open! Core

(* Merge adjacent literal parts; a string with no interpolations becomes
   [`Literal s]. *)
let string_parts (parts : Types.string_part list) =
  let rec merge (acc : Types.string_part list) (parts : Types.string_part list) =
    match acc, parts with
    | _, [] -> List.rev acc
    | Lit l1 :: acc, Lit l2 :: parts -> merge (Lit (l1 ^ l2) :: acc) parts
    | _, part :: parts -> merge (part :: acc) parts
  in
  match merge [] parts with
  | [] -> `Literal ""
  | [ Lit s ] -> `Literal s
  | parts -> `Interpolated (Iarray.of_list parts)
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
    { { desc = Lam { args = Iarray.singleton a; body } } |> Ast.uncurry_lambda }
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
  | s=string_lit
    { match s with
      | `Literal s -> { Ast.desc = Lit (String s) }
      | `Interpolated parts -> { Ast.desc = String_lit { parts } } }
  | LPAR e=expr RPAR { e }
  | LCURLY bindings=binding* RCURLY
    { { Ast.desc = Attrset (Iarray.of_list bindings) } }
  | LSQUARE exprs=expr_select* RSQUARE
    { { Ast.desc = List (Iarray.of_list exprs) } }
  ;

attr:
  | i=ident { Ident_attr i }
  | s=string_lit
    { match s with
      | `Literal s -> String_attr s
      | `Interpolated _ ->
        (* TODO: dynamic attribute names *)
        failwith "Interpolated attribute names are not yet supported" }
  ;

string_lit:
  | STRING_START parts=string_part* STRING_END { string_parts parts }
  ;

string_part:
  | s=STRING_PART { (Lit s : Types.string_part) }
  | DOLLAR_CURLY e=expr RCURLY { (Interp e : Types.string_part) }
  ;

binding:
  a=attr_path 
  EQUAL
  value=expr
  SEMI
  { (a, value) }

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

ident: i=IDENT { Ident.of_string i }

%%
