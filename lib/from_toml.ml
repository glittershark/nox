open! Core
open! Ox
open! Import

(* A document is parsed into tables that are added to as it's read, since a table's keys
   can be spread over the document, and then converted to a value.

   Most tables are small and only have values, so a table is an array of its values, which
   becomes the attrset without being copied, and a list of the tables in it. Keys are
   looked up by comparing identifiers, until there are enough to be worth an index. *)
type sub =
  | Table of table
  | Tables of { mutable rev : table list }
  (** An array of tables, made by [[[name]]] headers, newest first *)

and table =
  { mutable values : (Ident.t * Value.t) array
  (** The keys with values that are complete, including arrays and inline tables. Only the
      first [len] are set. *)
  ; mutable len : int
  ; mutable subs : (Ident.t * sub) list
  ; mutable sub_count : int
  ; mutable index : (string, slot) Hashtbl.t or_null
  (** Every key, by name, once there are [index_threshold] of them *)
  ; mutable attrs : Value.t Ident.Map.t or_null
  (** The attrset of [values], if it was made already and nothing was added since. Parts
      of a document that are parsed in parallel make it, so that it's made in parallel. *)
  ; mutable made_by : made_by
  }

(* What made a table, which decides what can add to it *)
and made_by =
  | Header (** A [[name]] header, or the table is the document or an inline table *)
  | Parent_of_header
  (** A header for a table in it. A header for the table itself can still define it. *)
  | Dotted_key (** A key with dots, which is the only kind that such keys can add to *)

and slot =
  | Value_slot
  | Sub_slot of sub

let index_threshold = 32

type state =
  { toml : string @@ global
  ; limit : int
  (** Where parsing stops, which is the end of the document, or of the part of it that's
      being parsed. Nothing at or after it is read. *)
  ; mutable pos : int
  ; loc : Location.t @@ global
  ; mutable scratch : Value.t array
  (** A stack of the elements of the arrays being parsed, so that an array is only
      allocated once its length is known. Only the first [scratch_len] are set. *)
  ; mutable scratch_len : int
  ; mutable buf : Buffer.t or_null (** For strings with escapes, made when it's needed *)
  ; mutable saw_nul : bool (** Whether the string being parsed has an escaped NUL *)
  ; mutable recent_keys : Ident.t array
  (** Keys that were parsed recently. If a key is here, it isn't interned again. *)
  }

let error ~loc message = Diagnostic.raise ~loc [%string "while parsing TOML: %{message}"]

let fail (st @ local) message =
  let line = 1 + String.count (String.prefix st.toml st.pos) ~f:(Char.equal '\n') in
  error ~loc:st.loc [%string "line %{line#Int}: %{message}"]
;;

(* Nix strings can't contain NUL, which TOML can escape as [\u0000]. That's the only way
   to get one, so [s] is only searched if there was such an escape. *)
let check_string (st @ local) s =
  if st.saw_nul
  then (
    st.saw_nul <- false;
    let shown = String.substr_replace_all s ~pattern:"\000" ~with_:"\u{2400}" in
    error
      ~loc:st.loc
      [%string
        "input string %{Diagnostic.quote shown} cannot be represented as Nix string \
         because it contains null bytes"]);
  s
;;

let at_end (st @ local) = st.pos >= st.limit

(* The next character, or NUL at the end, which can't be in a document, since Nix strings
   can't have one *)
let peek (st @ local) = if at_end st then '\000' else String.unsafe_get st.toml st.pos

let peek_at (st @ local) n =
  if st.pos + n >= st.limit then '\000' else String.unsafe_get st.toml (st.pos + n)
;;

let advance (st @ local) n = st.pos <- st.pos + n

let looking_at (st @ local) s =
  st.pos + String.length s <= st.limit
  && String.is_substring_at st.toml ~pos:st.pos ~substring:s
;;

let expect (st @ local) c =
  if Char.equal (peek st) c
  then advance st 1
  else if at_end st
  then fail st [%string "expected '%{c#Char}' but the document ended"]
  else fail st [%string "expected '%{c#Char}' but found '%{peek st#Char}'"]
;;

let skip_whitespace (st @ local) =
  while
    match peek st with
    | ' ' | '\t' -> true
    | _ -> false
  do
    advance st 1
  done
;;

let skip_comment (st @ local) =
  if Char.equal (peek st) '#'
  then
    while (not (at_end st)) && not (Char.equal (peek st) '\n') do
      advance st 1
    done
;;

(* Skips a newline, if there's one, and returns whether there was *)
let skip_newline (st @ local) =
  if Char.equal (peek st) '\n'
  then (
    advance st 1;
    true)
  else if Char.equal (peek st) '\r' && Char.equal (peek_at st 1) '\n'
  then (
    advance st 2;
    true)
  else false
;;

(* Whitespace, comments and newlines, which can be between the elements of an array *)
let rec skip_blank (st @ local) =
  skip_whitespace st;
  skip_comment st;
  if skip_newline st then skip_blank st
;;

(* The rest of a line, which can only have whitespace and a comment *)
let end_of_line (st @ local) =
  skip_whitespace st;
  skip_comment st;
  if not (at_end st || skip_newline st)
  then fail st [%string "expected the end of the line but found '%{peek st#Char}'"]
;;

let add_utf8 buf code =
  let add i = Buffer.add_char buf (Char.of_int_exn i) in
  if code < 0x80
  then add code
  else if code < 0x800
  then (
    add (0xc0 lor (code lsr 6));
    add (0x80 lor (code land 0x3f)))
  else if code < 0x10000
  then (
    add (0xe0 lor (code lsr 12));
    add (0x80 lor ((code lsr 6) land 0x3f));
    add (0x80 lor (code land 0x3f)))
  else (
    add (0xf0 lor (code lsr 18));
    add (0x80 lor ((code lsr 12) land 0x3f));
    add (0x80 lor ((code lsr 6) land 0x3f));
    add (0x80 lor (code land 0x3f)))
;;

(* An escape sequence in a basic string, after its backslash *)
let escape (st @ local) buf =
  let unicode digits =
    let mutable code = 0 in
    for _ = 1 to digits do
      (match Char.get_hex_digit (peek st) with
       | Some digit -> code <- (code * 16) + digit
       | None -> fail st "invalid unicode escape");
      advance st 1
    done;
    if code > 0x10ffff || (code >= 0xd800 && code <= 0xdfff)
    then fail st "unicode escape isn't a unicode scalar value";
    if code = 0 then st.saw_nul <- true;
    add_utf8 buf code
  in
  let c = peek st in
  advance st 1;
  match c with
  | 'b' -> Buffer.add_char buf '\b'
  | 't' -> Buffer.add_char buf '\t'
  | 'n' -> Buffer.add_char buf '\n'
  | 'f' -> Buffer.add_char buf '\012'
  | 'r' -> Buffer.add_char buf '\r'
  | '"' -> Buffer.add_char buf '"'
  | '\\' -> Buffer.add_char buf '\\'
  | 'u' -> unicode 4 [@nontail]
  | 'U' -> unicode 8 [@nontail]
  | c -> fail st [%string "invalid escape '\\%{c#Char}'"]
;;

let check_control (st @ local) c =
  if Char.to_int c < 0x20 || Char.equal c '\127'
  then fail st "control characters aren't allowed in strings"
;;

(* The buffer for a string with escapes, empty *)
let buffer (st @ local) =
  match st.buf with
  | This buf ->
    Buffer.clear buf;
    buf
  | Null ->
    let buf = Buffer.create 64 in
    st.buf <- This buf;
    buf
;;

(* A string on one line, in [quote]s, which is a basic string if [quote] is ['"'], with
   escapes, and otherwise a literal string, without *)
let single_line_string_slow (st @ local) ~quote =
  advance st 1;
  let buf = buffer st in
  let rec go () =
    if at_end st || Char.equal (peek st) '\n' then fail st "unterminated string";
    let c = peek st in
    advance st 1;
    if Char.equal c quote
    then ()
    else (
      if Char.equal c '\\' && Char.equal quote '"'
      then escape st buf
      else (
        if not (Char.equal c '\t') then check_control st c;
        Buffer.add_char buf c);
      go ())
  in
  go ();
  Buffer.contents buf
;;

(* Which characters end the part of a string that can be copied as it is: the quote, a
   character that isn't allowed, and for a basic string, a backslash. Indexed by
   character, which is cheaper than comparing each character with all of those. *)
let stops ~quote =
  String.init 256 ~f:(fun i ->
    let c = Char.of_int_exn i in
    if Char.equal c quote
       || (Char.equal c '\\' && Char.equal quote '"')
       || (i < 0x20 && not (Char.equal c '\t'))
       || i = 0x7f
    then '1'
    else '0')
;;

let basic_stops = stops ~quote:'"'
let literal_stops = stops ~quote:'\''

(* The first character from [i] on that's in [stops], or [limit] *)
let rec plain_string_end toml ~limit ~stops i =
  if i >= limit
     || Char.equal (String.unsafe_get stops (Char.to_int (String.unsafe_get toml i))) '1'
  then i
  else plain_string_end toml ~limit ~stops (i + 1)
;;

(* Most strings have no escapes, and are copied out of the document in one piece *)
let single_line_string (st @ local) ~quote =
  let start = st.pos + 1 in
  let stops = if Char.equal quote '"' then basic_stops else literal_stops in
  let stop = plain_string_end st.toml ~limit:st.limit ~stops start in
  if stop < st.limit && Char.equal (String.unsafe_get st.toml stop) quote
  then (
    st.pos <- stop + 1;
    String.sub st.toml ~pos:start ~len:(stop - start))
  else single_line_string_slow st ~quote
;;

(* A string in three [quote]s, which can span lines *)
let multi_line_string (st @ local) ~quote =
  advance st 3;
  (* A newline right after the opening quotes isn't part of the string *)
  ignore (skip_newline st : bool);
  let buf = buffer st in
  let rec go () =
    if at_end st then fail st "unterminated multi-line string";
    let c = peek st in
    if Char.equal c quote
    then (
      (* Three quotes end the string, and up to two more before them are part of it *)
      let mutable quotes = 0 in
      while Char.equal (peek st) quote do
        quotes <- quotes + 1;
        advance st 1
      done;
      if quotes < 3
      then (
        for _ = 1 to quotes do
          Buffer.add_char buf quote
        done;
        go ())
      else if quotes <= 5
      then
        for _ = 1 to quotes - 3 do
          Buffer.add_char buf quote
        done
      else fail st "too many quotes at the end of a multi-line string")
    else if Char.equal c '\\' && Char.equal quote '"'
    then (
      advance st 1;
      (* A backslash at the end of a line removes the newline and the whitespace after *)
      let start = st.pos in
      skip_whitespace st;
      if skip_newline st
      then
        while
          skip_whitespace st;
          skip_newline st
        do
          ()
        done
      else (
        st.pos <- start;
        escape st buf);
      go ())
    else (
      advance st 1;
      (match c with
       | '\t' | '\n' -> ()
       | '\r' when Char.equal (peek st) '\n' -> ()
       | c -> check_control st c);
      Buffer.add_char buf c;
      go ())
  in
  go ();
  Buffer.contents buf
;;

let string (st @ local) ~quote =
  let s =
    if Char.equal (peek_at st 1) quote && Char.equal (peek_at st 2) quote
    then multi_line_string st ~quote
    else single_line_string st ~quote
  in
  check_string st s
;;

let is_bare_key_char c =
  Char.is_alphanum c
  ||
  match c with
  | '_' | '-' -> true
  | _ -> false
;;

let recent_keys_length = 16

(* One part of a key, which is parts separated by dots *)
let key_part (st @ local) =
  match peek st with
  | ('"' | '\'') as quote ->
    Ident.of_string (check_string st (single_line_string st ~quote))
  | c when is_bare_key_char c ->
    let start = st.pos in
    while is_bare_key_char (peek st) do
      advance st 1
    done;
    let len = st.pos - start in
    if Array.length st.recent_keys = 0
    then st.recent_keys <- Array.create ~len:recent_keys_length (Ident.of_string "");
    let slot =
      ((len * 31)
       + (Char.to_int (String.unsafe_get st.toml start) * 7)
       + Char.to_int (String.unsafe_get st.toml (st.pos - 1)))
      land (recent_keys_length - 1)
    in
    let recent = Array.unsafe_get st.recent_keys slot in
    let name = Ident.name recent in
    if String.length name = len
       && String.is_substring_at st.toml ~pos:start ~substring:name
    then recent
    else (
      let key = Ident.of_string (String.sub st.toml ~pos:start ~len) in
      Array.unsafe_set st.recent_keys slot key;
      key)
  | _ when at_end st -> fail st "expected a key but the document ended"
  | c -> fail st [%string "expected a key but found '%{c#Char}'"]
;;

(* The parts of a key after [first], which whitespace has been skipped after *)
let rec key_rest (st @ local) =
  if Char.equal (peek st) '.'
  then (
    advance st 1;
    skip_whitespace st;
    let part = key_part st in
    skip_whitespace st;
    part :: key_rest st)
  else []
;;

let key (st @ local) =
  let first = key_part st in
  skip_whitespace st;
  first :: key_rest st
;;

(* A decimal integer of up to 18 digits, which fits in an [int], without underscores: what
   most numbers are. [Null] for anything else, without moving. *)
let plain_integer (st @ local) : Value.t or_null =
  let toml = st.toml in
  let len = st.limit in
  let negative = Char.equal (peek st) '-' in
  let start = if negative || Char.equal (peek st) '+' then st.pos + 1 else st.pos in
  let mutable i = start in
  let mutable n = 0 in
  while i < len && Char.is_digit (String.unsafe_get toml i) do
    n <- (n * 10) + Char.to_int (String.unsafe_get toml i) - Char.to_int '0';
    i <- i + 1
  done;
  let digits = i - start in
  if digits = 0
     || digits > 18
     || (digits > 1 && Char.equal (String.unsafe_get toml start) '0')
  then Null
  else (
    match if i < len then String.unsafe_get toml i else '\000' with
    (* More of a number, date or time *)
    | 'a' .. 'z' | 'A' .. 'Z' | '+' | '-' | '.' | '_' | ':' -> Null
    | _ ->
      st.pos <- i;
      This (Value.of_int (if negative then -n else n)))
;;

(* A number, which is everything up to what can't be in a number, date or time. Nothing is
   allocated on the heap but the value: the number is checked where it is in the document,
   and copied without its underscores into a buffer on the stack to convert. *)
let number (st @ local) : Value.t =
  let toml = st.toml in
  let start = st.pos in
  while
    match peek st with
    | '0' .. '9' | 'a' .. 'z' | 'A' .. 'Z' | '+' | '-' | '.' | '_' | ':' -> true
    | _ -> false
  do
    advance st 1
  done;
  let stop = st.pos in
  (* Only for errors *)
  let shown () = String.sub toml ~pos:start ~len:(stop - start) in
  let invalid () = fail st [%string "invalid value '%{shown ()}'"] in
  let char i = String.unsafe_get toml i in
  let is_digit_at i = i < stop && Char.is_digit (char i) in
  (* A date starts with a year and a dash, and a time with an hour and a colon *)
  if (is_digit_at start
      && is_digit_at (start + 1)
      && is_digit_at (start + 2)
      && is_digit_at (start + 3)
      && start + 4 < stop
      && Char.equal (char (start + 4)) '-')
     || (is_digit_at start
         && is_digit_at (start + 1)
         && start + 2 < stop
         && Char.equal (char (start + 2)) ':')
  then error ~loc:st.loc "Dates and times are not supported";
  let negative = Char.equal (char start) '-' in
  let has_sign = negative || Char.equal (char start) '+' in
  (* The number without its sign is from [first] up to [stop] *)
  let first = if has_sign then start + 1 else start in
  let is s =
    stop - first = String.length s && String.is_substring_at toml ~pos:first ~substring:s
  in
  let has_prefix s =
    stop - first >= String.length s && String.is_substring_at toml ~pos:first ~substring:s
  in
  (* Convert the number, which is an integer if [is_integer], and whose digits are the
     characters that [is_digit]. Underscores have to be between two digits. *)
  let convert ~is_integer ~is_digit : Value.t =
    let mutable underscores = 0 in
    for i = first to stop - 1 do
      if Char.equal (char i) '_'
      then (
        if not
             (i > first
              && i < stop - 1
              && is_digit (char (i - 1))
              && is_digit (char (i + 1)))
        then fail st [%string "underscores in '%{shown ()}' have to be between digits"];
        underscores <- underscores + 1)
    done;
    let sign = Bool.to_int negative in
    let buf = (Bytes.create [@alloc stack]) (sign + stop - first - underscores) in
    if negative then Bytes.unsafe_set buf 0 '-';
    let mutable len = sign in
    for i = first to stop - 1 do
      if not (Char.equal (char i) '_')
      then (
        Bytes.unsafe_set buf len (char i);
        len <- len + 1)
    done;
    let digits = Bytes.unsafe_to_string ~no_mutation_while_string_reachable:buf in
    if not is_integer
    then (
      let float = Float.of_string digits in
      (* Only [inf] is infinite *)
      if Float.is_inf float then fail st [%string "float '%{shown ()}' is out of range"];
      Float float)
    else (
      let out_of_range () = fail st [%string "integer '%{shown ()}' is out of range"] in
      match Int64.of_string digits with
      (* A hexadecimal, octal or binary number that doesn't fit wraps around to a negative *)
      | i when Int64.is_negative i && not negative -> out_of_range () [@nontail]
      | i -> Value.of_i64 (I64.unbox i)
      | exception _ -> out_of_range () [@nontail])
  in
  let with_base ~is_digit =
    (* A sign isn't allowed with a base, and there has to be a digit *)
    if has_sign || first + 2 >= stop then invalid ();
    for i = first + 2 to stop - 1 do
      if not (is_digit (char i) || Char.equal (char i) '_') then invalid ()
    done;
    convert ~is_integer:true ~is_digit [@nontail]
  in
  if is "inf"
  then Float (if negative then Float.neg_infinity else Float.infinity)
  else if is "nan"
  then Float Float.nan
  else if has_prefix "0x"
  then with_base ~is_digit:Char.is_hex_digit [@nontail]
  else if has_prefix "0o"
  then with_base ~is_digit:(fun c -> Char.between c ~low:'0' ~high:'7') [@nontail]
  else if has_prefix "0b"
  then with_base ~is_digit:(fun c -> Char.equal c '0' || Char.equal c '1') [@nontail]
  else (
    (* Digits, then optionally a dot and digits, then optionally an exponent *)
    let digits i =
      let mutable j = i in
      while j < stop && (Char.is_digit (char j) || Char.equal (char j) '_') do
        j <- j + 1
      done;
      if j = i then invalid ();
      j
    in
    let int_end = digits first in
    if int_end > first + 1 && Char.equal (char first) '0' then invalid ();
    let frac_end =
      if int_end < stop && Char.equal (char int_end) '.'
      then digits (int_end + 1)
      else int_end
    in
    let exp_end =
      if frac_end < stop && Char.equal (Char.lowercase (char frac_end)) 'e'
      then (
        let sign_end =
          if frac_end + 1 < stop
             && (Char.equal (char (frac_end + 1)) '+'
                 || Char.equal (char (frac_end + 1)) '-')
          then frac_end + 2
          else frac_end + 1
        in
        digits sign_end)
      else frac_end
    in
    if exp_end <> stop then invalid ();
    convert ~is_integer:(exp_end = int_end) ~is_digit:Char.is_digit [@nontail])
;;

(* What an array of values is filled with until they're set *)
let filler = Ident.of_string "", Value.Null

let new_table made_by =
  { values = [||]
  ; len = 0
  ; subs = []
  ; sub_count = 0
  ; index = Null
  ; attrs = Null
  ; made_by
  }
;;

let has_value table key =
  match table.index with
  | This index ->
    (match Hashtbl.find index (Ident.name key) with
     | Some Value_slot -> true
     | Some (Sub_slot _) | None -> false)
  | Null ->
    let values = table.values in
    let rec go i =
      i < table.len && (Ident.equal (fst (Array.unsafe_get values i)) key || go (i + 1))
    in
    go 0
;;

let find_sub table key : sub or_null =
  match table.index with
  | This index ->
    (match Hashtbl.find index (Ident.name key) with
     | Some (Sub_slot sub) -> This sub
     | Some Value_slot | None -> Null)
  | Null ->
    let rec go : (Ident.t * sub) list -> sub or_null = function
      | [] -> Null
      | (k, sub) :: rest -> if Ident.equal k key then This sub else go rest
    in
    go table.subs
;;

(* Note that [key] was added to [table], as [slot] *)
let added table key slot =
  match table.index with
  | This index -> Hashtbl.set index ~key:(Ident.name key) ~data:slot
  | Null ->
    if table.len + table.sub_count >= index_threshold
    then (
      let index = Hashtbl.create (module String) ~size:(2 * index_threshold) in
      for i = 0 to table.len - 1 do
        Hashtbl.set index ~key:(Ident.name (fst table.values.(i))) ~data:Value_slot
      done;
      List.iter table.subs ~f:(fun (key, sub) ->
        Hashtbl.set index ~key:(Ident.name key) ~data:(Sub_slot sub));
      table.index <- This index)
;;

(* [key] isn't in [table] *)
let add_value table key value =
  if table.len = Array.length table.values
  then (
    let values = Array.create ~len:(Int.max 8 (2 * table.len)) filler in
    Array.blit ~src:table.values ~src_pos:0 ~dst:values ~dst_pos:0 ~len:table.len;
    table.values <- values);
  Array.unsafe_set table.values table.len (key, value);
  table.len <- table.len + 1;
  table.attrs <- Null;
  added table key Value_slot
;;

(* [key] isn't in [table] *)
let add_sub table key sub =
  table.subs <- (key, sub) :: table.subs;
  table.sub_count <- table.sub_count + 1;
  added table key (Sub_slot sub)
;;

(* Sort the first [len] of [entries] by key. Tables are usually small. *)
let sort_entries (entries : (Ident.t * Value.t) array) ~len =
  if len > index_threshold
  then Array.sort entries ~pos:0 ~len ~compare:(fun (a, _) (b, _) -> Ident.compare a b)
  else
    for i = 1 to len - 1 do
      let entry = Array.unsafe_get entries i in
      let mutable j = i in
      while
        j > 0 && Ident.compare (fst (Array.unsafe_get entries (j - 1))) (fst entry) > 0
      do
        Array.unsafe_set entries j (Array.unsafe_get entries (j - 1));
        j <- j - 1
      done;
      Array.unsafe_set entries j entry
    done
;;

let rec sub_to_value : sub -> Value.t = function
  | Table table -> table_to_value table
  | Tables { rev } -> List (Iarray.of_list_rev_map rev ~f:table_to_value)

(* [table] can't be added to after this, since its values are sorted where they are *)
and table_to_value table : Value.t =
  let len = table.len + table.sub_count in
  match table.attrs with
  | This attrs ->
    Attrs
      #{ origin = Unknown
       ; attrs =
           List.fold table.subs ~init:attrs ~f:(fun attrs (key, sub) ->
             Map.add_exn attrs ~key ~data:(sub_to_value sub))
       }
  | Null when len = 0 -> Value.empty_attrs
  | Null ->
    let entries =
      if table.sub_count = 0
      then table.values
      else (
        let entries = Array.create ~len filler in
        Array.blit ~src:table.values ~src_pos:0 ~dst:entries ~dst_pos:0 ~len:table.len;
        List.iteri table.subs ~f:(fun i (key, sub) ->
          Array.unsafe_set entries (table.len + i) (key, sub_to_value sub));
        entries)
    in
    sort_entries entries ~len;
    Attrs
      #{ origin = Unknown
       ; attrs =
           Ident.Map.of_increasing_iterator_unchecked ~len ~f:(fun i ->
             Array.unsafe_get entries i)
       }
;;

let shown_key keys = String.concat ~sep:"." (List.map keys ~f:Ident.name)

let already_defined (st @ local) keys =
  fail st [%string "key '%{shown_key keys}' is already defined"]
;;

(* Set the key [keys] in [table] to [value]. Each part but the last is a table, which is
   made if it isn't there. *)
let set (st @ local) table keys value =
  let not_a_table () =
    fail st [%string "key '%{shown_key keys}' is in something that isn't a table"]
  in
  let rec go table = function
    | [] -> assert false
    | [ key ] ->
      if has_value table key || Or_null.is_this (find_sub table key)
      then already_defined st keys;
      add_value table key value
    | key :: rest ->
      (match find_sub table key with
       | This (Table ({ made_by = Dotted_key; _ } as sub)) -> go sub rest
       | This (Table { made_by = Header | Parent_of_header; _ }) ->
         fail st [%string "key '%{shown_key keys}' is in a table that a header made"]
       | This (Tables _) -> not_a_table ()
       | Null ->
         if has_value table key then not_a_table ();
         let sub = new_table Dotted_key in
         add_sub table key (Table sub);
         go sub rest)
  in
  go table keys [@nontail]
;;

let push (st @ local) value =
  if st.scratch_len = Array.length st.scratch
  then (
    let scratch = Array.create ~len:(Int.max 16 (2 * st.scratch_len)) Value.Null in
    Array.blit ~src:st.scratch ~src_pos:0 ~dst:scratch ~dst_pos:0 ~len:st.scratch_len;
    st.scratch <- scratch);
  Array.unsafe_set st.scratch st.scratch_len value;
  st.scratch_len <- st.scratch_len + 1
;;

let rec value (st @ local) : Value.t =
  match peek st with
  | ('"' | '\'') as quote -> String (string st ~quote)
  | '[' -> array st
  | '{' -> inline_table st
  | _ when looking_at st "true" && not (is_bare_key_char (peek_at st 4)) ->
    advance st 4;
    True
  | _ when looking_at st "false" && not (is_bare_key_char (peek_at st 5)) ->
    advance st 5;
    False
  | '0' .. '9' | '+' | '-' | 'i' | 'n' ->
    (match plain_integer st with
     | This value -> value
     | Null -> number st)
  | _ when at_end st -> fail st "expected a value but the document ended"
  | c -> fail st [%string "expected a value but found '%{c#Char}'"]

and array (st @ local) : Value.t =
  advance st 1;
  (* The elements are pushed on the stack, above those of the arrays that this one is in *)
  let base = st.scratch_len in
  array_elements st;
  expect st ']';
  let len = st.scratch_len - base in
  st.scratch_len <- base;
  List
    (if len = 0
     then [::]
     else
       Iarray.unsafe_of_array__promise_no_mutation (Array.sub st.scratch ~pos:base ~len))

and array_elements (st @ local) =
  skip_blank st;
  if not (Char.equal (peek st) ']')
  then (
    push st (value st);
    skip_blank st;
    if Char.equal (peek st) ','
    then (
      advance st 1;
      array_elements st))

and inline_table (st @ local) : Value.t =
  advance st 1;
  let table = new_table Header in
  skip_whitespace st;
  if not (Char.equal (peek st) '}') then inline_table_entries st table;
  expect st '}';
  table_to_value table

and inline_table_entries (st @ local) table =
  skip_whitespace st;
  key_value st table;
  skip_whitespace st;
  if Char.equal (peek st) ','
  then (
    advance st 1;
    inline_table_entries st table)

(* [key = value], which sets [key] in [table] *)
and key_value (st @ local) table =
  let first = key_part st in
  skip_whitespace st;
  if Char.equal (peek st) '.'
  then (
    let keys = first :: key_rest st in
    expect st '=';
    skip_whitespace st;
    set st table keys (value st))
  else (
    (* Most keys have one part *)
    expect st '=';
    skip_whitespace st;
    let value = value st in
    if has_value table first || Or_null.is_this (find_sub table first)
    then already_defined st [ first ];
    add_value table first value)
;;

(* The table that a [[keys]] header names, in [root], which is made if it isn't there.
   Each part but the last is a table, or the newest table in an array of tables. *)
let table_for_header (st @ local) root keys ~is_array =
  let already_defined () =
    fail st [%string "table '%{shown_key keys}' is already defined"]
  in
  let rec go table = function
    | [] -> assert false
    | [ key ] ->
      (match find_sub table key with
       | Null ->
         if has_value table key then already_defined ();
         let sub = new_table Header in
         add_sub table key (if is_array then Tables { rev = [ sub ] } else Table sub);
         sub
       | This (Table sub) ->
         (match sub.made_by with
          | Parent_of_header when not is_array -> ()
          | Parent_of_header | Header | Dotted_key -> already_defined ());
         sub.made_by <- Header;
         sub
       | This (Tables tables) ->
         if not is_array then already_defined ();
         let sub = new_table Header in
         tables.rev <- sub :: tables.rev;
         sub)
    | key :: rest ->
      (match find_sub table key with
       | This (Table sub) | This (Tables { rev = sub :: _ }) -> go sub rest
       | This (Tables { rev = [] }) -> assert false
       | Null ->
         if has_value table key
         then
           fail
             st
             [%string "table '%{shown_key keys}' is in something that isn't a table"];
         let sub = new_table Parent_of_header in
         add_sub table key (Table sub);
         go sub rest)
  in
  go root keys [@nontail]
;;

(* The lines of the document from here on. [table] is the one that [key = value] lines are
   in, which is the last header's. *)
let rec lines (st @ local) root table =
  skip_whitespace st;
  if at_end st
  then ()
  else if Char.equal (peek st) '#' || Char.equal (peek st) '\n' || looking_at st "\r\n"
  then (
    end_of_line st;
    lines st root table)
  else if Char.equal (peek st) '['
  then (
    let is_array = Char.equal (peek_at st 1) '[' in
    advance st (if is_array then 2 else 1);
    skip_whitespace st;
    let keys = key st in
    expect st ']';
    if is_array then expect st ']';
    end_of_line st;
    lines st root (table_for_header st root keys ~is_array))
  else (
    key_value st table;
    end_of_line st;
    lines st root table)
;;

(* Allocated on the caller's stack, since it's only used while parsing *)
let state ~loc toml ~pos ~limit = exclave_
  stack_
    { toml
    ; limit
    ; pos
    ; loc
    ; scratch = [||]
    ; scratch_len = 0
    ; buf = Null
    ; saw_nul = false
    ; recent_keys = [||]
    }
;;

let sequential ~loc toml =
  let st = state ~loc toml ~pos:0 ~limit:(String.length toml) in
  let root = new_table Header in
  lines st root root;
  table_to_value root
;;

(* A big document is cut into parts at headers, and the parts are parsed in parallel. A
   header's table depends on the headers before it, so a part is parsed into its sections,
   and the sections are put together in order afterwards.

   If any of that fails, the document is parsed again in order. That gives the right
   error, or the value if the document was cut in the wrong place. *)

(* A header and the [key = value] lines after it, in a table of their own. What's before
   the first header has no [keys]. *)
type section =
  { keys : Ident.t list
  ; is_array : bool
  ; body : table
  }

(* The sections of parts of the document, in order *)
type sections =
  | Part of section list
  | Parts of sections * sections

(* The sections from here to [st.limit], newest first. [section] is the one that
   [key = value] lines are in. *)
let rec sections_rev (st @ local) section acc =
  skip_whitespace st;
  if at_end st
  then section :: acc
  else if Char.equal (peek st) '#' || Char.equal (peek st) '\n' || looking_at st "\r\n"
  then (
    end_of_line st;
    sections_rev st section acc)
  else if Char.equal (peek st) '['
  then (
    let is_array = Char.equal (peek_at st 1) '[' in
    advance st (if is_array then 2 else 1);
    skip_whitespace st;
    let keys = key st in
    expect st ']';
    if is_array then expect st ']';
    end_of_line st;
    sections_rev st { keys; is_array; body = new_table Header } (section :: acc))
  else (
    key_value st section.body;
    end_of_line st;
    sections_rev st section acc)
;;

(* Parts are at least this long, so that parsing one is worth more than starting it *)
let part_length = 16 * 1024

(* Whether the line at [pos] looks like a header: it starts with a bracket and a key, and
   ends with a bracket. This is true of some lines that aren't headers, such as in a
   string that spans lines, and then the part before doesn't parse. *)
let looks_like_header toml ~pos =
  let len = String.length toml in
  let rec skip_spaces i =
    if i < len && (Char.equal toml.[i] ' ' || Char.equal toml.[i] '\t')
    then skip_spaces (i + 1)
    else i
  in
  let start = skip_spaces pos in
  start < len
  && Char.equal toml.[start] '['
  &&
  let key =
    skip_spaces
      (if start + 1 < len && Char.equal toml.[start + 1] '[' then start + 2 else start + 1)
  in
  key < len
  && (is_bare_key_char toml.[key]
      || Char.equal toml.[key] '"'
      || Char.equal toml.[key] '\'')
  &&
  let line_end =
    match String.index_from toml key '\n' with
    | Some i -> i
    | None -> len
  in
  let rec last i =
    if i > key
       && (Char.equal toml.[i - 1] ' '
           || Char.equal toml.[i - 1] '\t'
           || Char.equal toml.[i - 1] '\r')
    then last (i - 1)
    else i
  in
  Char.equal toml.[last line_end - 1] ']'
;;

(* Where each part starts, and the end of the document: the first line that looks like a
   header in each [part_length] of the document *)
let part_bounds toml ~part_length =
  let len = String.length toml in
  let rec next_header pos =
    (* [pos] is the start of a line *)
    if pos >= len
    then len
    else if looks_like_header toml ~pos
    then pos
    else (
      match String.index_from toml pos '\n' with
      | Some i -> next_header (i + 1)
      | None -> len)
  in
  let rec go start acc =
    if start >= len
    then List.rev (len :: acc)
    else (
      let next =
        if start + part_length >= len
        then len
        else (
          match String.index_from toml (start + part_length) '\n' with
          | Some i -> next_header (i + 1)
          | None -> len)
      in
      go next (start :: acc))
  in
  Iarray.of_list (go 0 [])
;;

(* Make [table.attrs], here rather than when the sections are put together, which isn't
   done in parallel *)
let make_attrs table =
  if table.len > 0
  then (
    sort_entries table.values ~len:table.len;
    table.attrs
    <- This
         (Ident.Map.of_increasing_iterator_unchecked ~len:table.len ~f:(fun i ->
            Array.unsafe_get table.values i)))
;;

(* The sections of the parts from [first] up to [last] *)
let rec parse_parts par ~loc toml ~(bounds : int iarray) ~first ~last =
  if last - first = 1
  then (
    let st =
      state ~loc toml ~pos:(Iarray.get bounds first) ~limit:(Iarray.get bounds last)
    in
    let before_header = { keys = []; is_array = false; body = new_table Header } in
    let sections = List.rev (sections_rev st before_header []) in
    (* Only the first part can have lines before a header. In another part, they belong to
       a header in the part before, so the document was cut in the wrong place. *)
    if first > 0 && before_header.body.len + before_header.body.sub_count > 0
    then fail st "a part of the document doesn't start with a header";
    List.iter sections ~f:(fun section -> make_attrs section.body);
    Part sections)
  else (
    let middle = (first + last) / 2 in
    let #(left, right) =
      Parallel.fork_join2
        par
        (fun par -> parse_parts par ~loc toml ~bounds ~first ~last:middle)
        (fun par -> parse_parts par ~loc toml ~bounds ~first:middle ~last)
    in
    Parts (left, right))
;;

(* Add what's in [body] to [table], as if its lines had been parsed into [table] *)
let rec add_body (st @ local) table body =
  if table.len = 0 && table.sub_count = 0
  then (
    table.values <- body.values;
    table.len <- body.len;
    table.subs <- body.subs;
    table.sub_count <- body.sub_count;
    table.index <- body.index;
    table.attrs <- body.attrs)
  else (
    for i = 0 to body.len - 1 do
      let key, value = body.values.(i) in
      if has_value table key || Or_null.is_this (find_sub table key)
      then already_defined st [ key ];
      add_value table key value
    done;
    (* The tables in [body] are the ones that dotted keys made *)
    List.iter (List.rev body.subs) ~f:(fun (key, sub) ->
      match find_sub table key, sub with
      | Null, _ ->
        if has_value table key then already_defined st [ key ];
        add_sub table key sub
      | This (Table ({ made_by = Dotted_key; _ } as existing)), Table dotted ->
        add_body st existing dotted
      | This (Table _), _ | This (Tables _), _ -> already_defined st [ key ])
    [@nontail])
;;

let rec add_sections (st @ local) root = function
  | Parts (left, right) ->
    add_sections st root left;
    add_sections st root right
  | Part sections ->
    List.iter sections ~f:(fun { keys; is_array; body } ->
      let table =
        match keys with
        | [] -> root
        | _ :: _ -> table_for_header st root keys ~is_array
      in
      add_body st table body)
    [@nontail]
;;

let in_parts par ~loc ~part_length toml =
  let bounds = part_bounds toml ~part_length in
  let parts = Iarray.length bounds - 1 in
  if parts < 2
  then sequential ~loc toml
  else (
    match
      let sections = parse_parts par ~loc toml ~bounds ~first:0 ~last:parts in
      let root = new_table Header in
      add_sections (state ~loc toml ~pos:0 ~limit:0) root sections;
      table_to_value root
    with
    | value -> value
    | exception Diagnostic.Error _ -> sequential ~loc toml)
;;

let from_toml par ~loc toml = in_parts par ~loc ~part_length toml

module For_testing = struct
  let sequential = sequential
  let in_parts = in_parts
end
