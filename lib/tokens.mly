(* The parser's tokens, separate so that the lexer can use them while the parser is a
   functor (see menhir_parser.mly) *)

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

%%
