open! Core
open! Ox
open! Import

type lambda = Types.lambda =
  { args : Ast.argument iarray
  ; body : (Ast.expr[@sexp.opaque])
  ; env : (Types.env[@sexp.opaque])
  ; loc : Location.t [@sexp_drop_if Fn.const true]
  }
[@@deriving sexp_of]

let quickcheck_observer_lambda = Quickcheck.Observer.singleton ()
let quickcheck_shrinker_lambda = Quickcheck.Shrinker.empty ()

module T = struct
  type t = Types.value =
    | Null
    | True
    | False
    | Integer of i64
    | Float of (float[@quickcheck.generator Float.gen_normal])
    | String of string
    | String_with_context of
        { s : string
        ; context : String_context.t
        }
    | Path of File_path.Absolute.t
    | Attrs of attrs
    | List of t iarray
    | Lambda of lambda [@quickcheck.do_not_generate]
    | Builtin of Builtin.t [@quickcheck.do_not_generate]
    | Thunk of { mutable state : t Thunk.repr [@atomic] }

  and attrs = Types.attrs =
    #{ attrs : t Map.M(Ident).t
     ; origin : Types.origin
     }

  let rec sexp_of_t : t -> Sexp.t = function
    | Null -> Atom "Null"
    | True -> Atom "True"
    | False -> Atom "False"
    | Integer i -> List [ Atom "Integer"; [%sexp_of: i64] i ]
    | Float f -> List [ Atom "Float"; [%sexp_of: float] f ]
    | String s -> List [ Atom "String"; [%sexp_of: string] s ]
    | String_with_context { s; context } ->
      List
        [ Atom "String_with_context"
        ; List [ Atom "s"; [%sexp_of: string] s ]
        ; List [ Atom "context"; [%sexp_of: String_context.t] context ]
        ]
    | Path p -> List [ Atom "Path"; [%sexp_of: File_path.Absolute.t] p ]
    | Attrs attrs -> List [ Atom "Attrs"; sexp_of_attrs attrs ]
    | List l -> List [ Atom "List"; [%sexp_of: t iarray] l ]
    | Lambda l -> List [ Atom "Lambda"; [%sexp_of: lambda] l ]
    | Builtin b -> List [ Atom "Builtin"; [%sexp_of: Builtin.t] b ]
    | Thunk thunk -> List [ Atom "Thunk"; Thunk.sexp_of_repr sexp_of_t thunk.state ]

  and sexp_of_attrs #{ attrs; origin = _ } =
    Sexp.List [ List [ Atom "attrs"; [%sexp_of: t Map.M(Ident).t] attrs ] ]
  ;;
end

include T

let quickcheck_generator =
  let module G = Base_quickcheck.Generator in
  let leaves : (float * t G.t) list @ portable =
    [ 1., (G.return [@mode portable]) Null
    ; 1., (G.return [@mode portable]) True
    ; 1., (G.return [@mode portable]) False
    ; ( 1.
      , (G.map [@mode portable]) Int64.quickcheck_generator ~f:(fun i ->
          Integer (I64.unbox i)) )
    ; 1., (G.map [@mode portable]) Float.gen_normal ~f:(fun f -> Float f)
    ; 1., (G.map [@mode portable]) String.quickcheck_generator ~f:(fun s -> String s)
    ; ( 1.
      , (G.map [@mode portable])
          ((G.both [@mode portable])
             String.quickcheck_generator
             String_context.quickcheck_generator)
          ~f:(fun (s, context) -> String_with_context { s; context }) )
    ; ( 1.
      , (G.map [@mode portable]) File_path.Absolute.quickcheck_generator ~f:(fun p ->
          Path p) )
    ]
  in
  let nodes (sub : t G.t @ portable) : (float * t G.t) list @ portable =
    [ ( 1.
      , (G.map [@mode portable])
          ((G.map_t_m [@mode portable]) (module Ident) Ident.quickcheck_generator sub)
          ~f:(fun attrs -> Attrs #{ attrs; origin = Unknown }) )
    ; ( 1.
      , (G.map [@mode portable]) ((G.list [@mode portable]) sub) ~f:(fun l ->
          List (Iarray.of_list l)) )
    ; 1., (G.map [@mode portable]) sub ~f:(fun v -> Thunk { state = Thunk.computed v })
    ]
  in
  (G.weighted_recursive_union [@mode portable]) leaves ~f:nodes
;;

let quickcheck_shrinker = Base_quickcheck.Shrinker.atomic

module Attrs = struct
  type t = Types.attrs =
    #{ attrs : T.t Map.M(Ident).t
     ; origin : Types.origin
     }

  let sexp_of_t = T.sexp_of_attrs
  let of_alist_exn alist = #{ attrs = Ident.Map.of_alist_exn alist; origin = Unknown }

  let update left right =
    let attrs =
      Map.merge_by_case
        ~first:Keep
        ~second:Keep
        ~both:Keep_second
        left.#attrs
        right.#attrs
    in
    #{ attrs; origin = Origin.update ~left ~right attrs }
  ;;

  let location #{ attrs; origin } ident =
    if Map.mem attrs ident then Origin.find origin ident else Null
  ;;

  let find_exn ?notes #{ attrs; origin = _ } ~loc ident =
    match Map.find_or_null attrs ident with
    | This value -> value
    | Null ->
      Diagnostic.raise
        ?notes
        ~loc
        [%string "attribute %{Diagnostic.quote (Ident.name ident)} missing"]
  ;;
end

module Lambda = struct
  type t = Types.lambda =
    { args : Ast.argument iarray
    ; body : (Ast.expr[@sexp.opaque])
    ; env : Types.env
    ; loc : Location.t [@sexp_drop_if Fn.const true]
    }
  [@@deriving sexp_of]

  let sexp_of_t = sexp_of_lambda
end

let force par : t -> t = function
  (* Not a tail call, so that the handle on the thunk's state is on the stack *)
  | Thunk thunk -> Thunk.force par [%atomic.loc thunk.state] [@nontail]
  | t -> t
;;

let rec recursive_force par : t -> t = function
  | Thunk thunk -> Thunk.force par [%atomic.loc thunk.state] |> recursive_force par
  | t -> t
;;

(* Nix's default [max-call-depth], which deeply nested values exceed rather than
   overflowing the stack *)
(* TODO: Make a dynamic? *)
let max_deep_force_nesting = 10_000

(* [Thunk.deep_force]'s [children] for values, which are [nesting] lists, attrsets and
   thunks deep *)
let rec deep_force_children ~loc par nesting v ~force : Thunk.Deep_force.t =
  if nesting > max_deep_force_nesting
  then Diagnostic.raise ~loc "stack overflow; max-call-depth exceeded";
  let nesting = nesting + 1 in
  match v with
  | Thunk _ -> force par nesting v
  | List vs ->
    Parallel.Arrays.Iarray.fold
      par
      (Parallel.Arrays.Iarray.of_iarray vs)
      ~init:(fun () -> Thunk.Deep_force.forced)
      ~f:(fun par acc v ->
        Thunk.Deep_force.combine acc (deep_force_children ~loc par nesting v ~force))
      ~combine:(fun _ a b -> Thunk.Deep_force.combine a b)
  | Attrs #{ attrs; origin = _ } ->
    Parallel.Map.fold
      par
      attrs
      ~init:(fun () -> Thunk.Deep_force.forced)
      ~f:(fun par ~key:_ ~data acc ->
        Thunk.Deep_force.combine acc (deep_force_children ~loc par nesting data ~force))
      ~combine:(fun _ a b -> Thunk.Deep_force.combine a b)
  | Null
  | True
  | False
  | Integer _
  | Float _
  | String _
  | String_with_context _
  | Path _
  | Lambda _
  | Builtin _ -> Thunk.Deep_force.forced
;;

(* Where the state of the thunk [v] is *)
let thunk_state (v : t) =
  match v with
  | Thunk thunk -> exclave_ [%atomic.loc thunk.state]
  | _ -> assert false
;;

let deep_force par ~loc v =
  let v = recursive_force par v in
  Thunk.deep_force par 0 v ~children:(deep_force_children ~loc) ~loc:thunk_state;
  v
;;

let create_string_with_context s (context : String_context.t or_null) : t =
  match context with
  | Null -> String s
  | This context -> String_with_context { s; context }
;;

let context : t -> String_context.t or_null = function
  | String_with_context { s = _; context } -> This context
  | _ -> Null
;;

let string_or_null : t -> string or_null = function
  | String s | String_with_context { s; context = _ } -> This s
  | _ -> Null
;;

let to_bool : t -> bool or_null = function
  | True -> This true
  | False -> This false
  | _ -> Null
;;

let is_string : t -> bool = function
  | String _ | String_with_context _ -> true
  | _ -> false
;;

(* Values that print the same way whether or not we force thunks *)
let scalar_to_string : t -> string or_null = function
  | Null -> This "null"
  | True -> This "true"
  | False -> This "false"
  | Integer i -> This (I64.to_string i)
  (* Nix uses C++'s default stream formatting: [%g], with 6 significant digits. That
     prints NaN with its sign, which OCaml's [%g] doesn't. *)
  | Float f when Float.is_nan f -> This (if Float.ieee_negative f then "-nan" else "nan")
  | Float f -> This (sprintf "%g" f)
  | String s | String_with_context { s; context = _ } -> This (Ident.string_literal s)
  | Path p -> This (File_path.Absolute.to_string p)
  | Builtin builtin -> This [%string "«primop %{Builtin.name builtin#Ident}»"]
  | Lambda _ -> This "<lambda>"
  | Attrs _ | List _ | Thunk _ -> Null
;;

let attrs_to_string ~(f : _ @ local) attrs =
  String.concat
    [ "{ "
    ; Map.fold attrs ~init:"" ~f:(fun ~key ~data acc ->
        String.concat [ acc; Ident.to_string key; " = "; f data; "; " ])
    ; "}"
    ]
;;

let list_to_string ~(f : _ @ local) l =
  String.concat [ "["; Iarray.fold l ~init:"" ~f:(fun acc v -> acc ^ " " ^ f v); " ]" ]
;;

let rec describe t =
  match scalar_to_string t with
  | This s -> s
  | Null ->
    (match t with
     | Attrs #{ attrs; origin = _ } -> attrs_to_string attrs ~f:describe
     | List l -> list_to_string l ~f:describe
     | Thunk thunk ->
       (match Thunk.peek thunk.state with
        | This v -> describe v
        | Null -> "«thunk»")
     | _ -> assert false)
;;

let type_name : t -> string = function
  | Null -> "null"
  | True | False -> "a Boolean"
  | Integer _ -> "an integer"
  | Float _ -> "a float"
  | String _ | String_with_context _ -> "a string"
  | Path _ -> "a path"
  | Attrs _ -> "a set"
  | List _ -> "a list"
  | Lambda _ -> "a function"
  | Builtin _ -> "a built-in function"
  | Thunk _ -> "a thunk"
;;

let is_callable = function
  | Lambda _ | Builtin _ -> true
  | Attrs #{ attrs; origin = _ } -> Map.mem attrs Ident.Predef.functor_
  | Null
  | True
  | False
  | Integer _
  | Float _
  | String _
  | String_with_context _
  | Path _
  | List _
  | Thunk _ -> false
;;

let describe_for_note v = "value: " ^ describe v

let type_error ?labels ~loc ~expected v =
  Diagnostic.raise
    ?labels
    ~loc
    ~notes:[ describe_for_note v ]
    [%string "expected %{expected} but found %{type_name v}"]
;;

let string_exn par ~loc v =
  match recursive_force par v with
  | String s | String_with_context { s; context = _ } -> s
  | v -> type_error ~loc ~expected:"a string" v
;;

let raise_context ~loc s context =
  Diagnostic.raise
    ~loc
    [%string
      "the string %{Diagnostic.quote s} is not allowed to refer to a store path (such as \
       %{Diagnostic.quote (String_context.Element.to_string (String_context.first \
       context))})"]
;;

let check_no_context ~loc s (context : String_context.t or_null) =
  match context with
  | Null -> ()
  | This context -> raise_context ~loc s context
;;

let string_without_context_exn par ~loc v =
  match recursive_force par v with
  | String s -> s
  | String_with_context { s; context } -> raise_context ~loc s context
  | v -> type_error ~loc ~expected:"a string" v
;;

let overflow ~loc ~verb ~op i1 i2 : unit =
  Diagnostic.raise
    ~loc
    [%string "integer overflow in %{verb} %{I64.to_string i1} %{op} %{I64.to_string i2}"]
;;

(* Integer arithmetic which raises on overflow instead of wrapping *)
module Checked = struct
  open I64.O

  let add ~loc i1 i2 =
    let res = i1 + i2 in
    (* Overflow iff the operands have the same sign, and the result has the other one *)
    if Bool.equal (i1 >= #0L) (i2 >= #0L) && not (Bool.equal (res >= #0L) (i1 >= #0L))
    then overflow ~loc ~verb:"adding" ~op:"+" i1 i2;
    res
  ;;

  let sub ~loc i1 i2 =
    let res = i1 - i2 in
    if (not (Bool.equal (i1 >= #0L) (i2 >= #0L)))
       && not (Bool.equal (res >= #0L) (i1 >= #0L))
    then overflow ~loc ~verb:"subtracting" ~op:"-" i1 i2;
    res
  ;;

  let mul ~loc i1 i2 =
    let res = i1 * i2 in
    if i1 <> #0L
       && ((i1 = I64.minus_one && i2 = I64.min_value)
           || (i2 = I64.minus_one && i1 = I64.min_value)
           || res / i1 <> i2)
    then overflow ~loc ~verb:"multiplying" ~op:"*" i1 i2;
    res
  ;;

  let div ~loc i1 i2 =
    if i1 = I64.min_value && i2 = I64.minus_one
    then overflow ~loc ~verb:"dividing" ~op:"/" i1 i2;
    i1 / i2
  ;;
end

let float_of_i64 i = Float_u.to_float (I64.to_f64 i)
let min_small_integer = -256
let max_small_integer = 1023

let small_integers : t iarray =
  Iarray.init
    (max_small_integer - min_small_integer + 1)
    ~f:(fun i -> Integer (I64.of_int (i + min_small_integer)))
;;

let of_int i : t =
  if i >= min_small_integer && i <= max_small_integer
  then Iarray.unsafe_get small_integers (i - min_small_integer)
  else Integer (I64.of_int i)
;;

let of_i64 i : t =
  if I64.O.(i >= I64.of_int min_small_integer && i <= I64.of_int max_small_integer)
  then Iarray.unsafe_get small_integers (I64.to_int_trunc i - min_small_integer)
  else Integer i
;;

(* Arithmetic on two numbers: integers if both are integers, otherwise floats. [v1] and
   [v2] must already be forced. *)
let arith_forced ~loc v1 v2 ~(op : string) ~int ~float : t =
  match #(v1, v2) with
  | #(Integer i1, Integer i2) -> of_i64 (int ~loc i1 i2)
  | #(Integer i1, Float f2) -> Float (float (float_of_i64 i1) f2)
  | #(Float f1, Integer i2) -> Float (float f1 (float_of_i64 i2))
  | #(Float f1, Float f2) -> Float (float f1 f2)
  | #(v1, v2) ->
    let v1_type = type_name v1 in
    let v2_type = type_name v2 in
    Diagnostic.raise
      ~loc
      (match op with
       | "+" -> [%string "cannot add %{v2_type} to %{v1_type}"]
       | "-" -> [%string "cannot subtract %{v2_type} from %{v1_type}"]
       | "*" -> [%string "cannot multiply %{v1_type} by %{v2_type}"]
       | _ -> [%string "cannot divide %{v1_type} by %{v2_type}"])
;;

let arith par ~loc v1 v2 ~op ~int ~float =
  arith_forced ~loc (recursive_force par v1) (recursive_force par v2) ~op ~int ~float
;;

let plus par ~loc v1 v2 =
  let v1 = recursive_force par v1 in
  let v2 = recursive_force par v2 in
  match #(v1, v2) with
  | #(String s1, String s2) -> String (s1 ^ s2)
  | #( (String s1 | String_with_context { s = s1; context = _ })
     , (String s2 | String_with_context { s = s2; context = _ }) ) ->
    create_string_with_context
      (s1 ^ s2)
      (String_context.union_or_null (context v1) (context v2))
  | #(v1, v2) -> arith_forced ~loc v1 v2 ~op:"+" ~int:Checked.add ~float:Float.( + )
;;

let add par ~loc v1 v2 = arith par ~loc v1 v2 ~op:"+" ~int:Checked.add ~float:Float.( + )

let minus par ~loc v1 v2 =
  arith par ~loc v1 v2 ~op:"-" ~int:Checked.sub ~float:Float.( - )
;;

let mul par ~loc v1 v2 = arith par ~loc v1 v2 ~op:"*" ~int:Checked.mul ~float:Float.( * )

let div par ~loc v1 v2 =
  let v1 = recursive_force par v1 in
  let v2 = recursive_force par v2 in
  (* Dividing by zero is an error even for floats *)
  (match v2 with
   | Integer i when I64.equal i #0L -> Diagnostic.raise ~loc "division by zero"
   | Float f when Float.equal f 0. -> Diagnostic.raise ~loc "division by zero"
   | _ -> ());
  arith_forced ~loc v1 v2 ~op:"/" ~int:Checked.div ~float:Float.( / )
;;

let negate par ~loc v : t =
  (* Nix defines [-x] as [0 - x], so [-(0.0)] is [0.0], not [-0.0] *)
  match recursive_force par v with
  | Integer i -> Integer (Checked.sub ~loc #0L i)
  | Float f -> Float (0. -. f)
  | v -> type_error ~loc ~expected:"a number" v
;;

(* Nix's [CompareValues]: numbers, strings and paths compare in the obvious way, and lists
   compare lexicographically. *)
let rec compare (par : Parallel.t @ local) ~loc v1 v2 =
  (* Values that are neither less than nor greater than each other, such as NaN and
     anything, compare as equal *)
  let[@inline] compare_i64 a b = I64.(if a < b then -1 else if b < a then 1 else 0) in
  let[@inline] compare_float a b = Float.(if a < b then -1 else if b < a then 1 else 0) in
  match #(recursive_force par v1, recursive_force par v2) with
  | #(Integer i1, Integer i2) -> compare_i64 i1 i2
  | #(Float f1, Float f2) -> compare_float f1 f2
  | #(Integer i1, Float f2) -> compare_float (float_of_i64 i1) f2
  | #(Float f1, Integer i2) -> compare_float f1 (float_of_i64 i2)
  | #( (String s1 | String_with_context { s = s1; context = _ })
     , (String s2 | String_with_context { s = s2; context = _ }) ) -> String.compare s1 s2
  | #(Path p1, Path p2) ->
    String.compare (File_path.Absolute.to_string p1) (File_path.Absolute.to_string p2)
  | #(List l1, List l2) ->
    let len1 = Iarray.length l1 in
    let len2 = Iarray.length l2 in
    let rec loop i =
      if i >= len2
      then if i >= len1 then 0 else 1
      else if i >= len1
      then -1
      else (
        match compare par ~loc (Iarray.unsafe_get l1 i) (Iarray.unsafe_get l2 i) with
        | 0 -> loop (i + 1)
        | c -> c)
    in
    loop 0 [@nontail]
  | #(v1, v2) ->
    let v1_type = type_name v1 in
    let v2_type = type_name v2 in
    Diagnostic.raise
      ~loc
      ~notes:[ [%string "values: %{describe v1} and %{describe v2}"] ]
      (if String.equal v1_type v2_type
       then
         [%string
           "cannot compare %{v1_type} with %{v2_type}; values of that type are \
            incomparable"]
       else [%string "cannot compare %{v1_type} with %{v2_type}"])
;;

let less_than par ~loc v1 v2 = compare par ~loc v1 v2 < 0
let thunk f : t = Thunk { state = Thunk.uncomputed f }
let of_bool b : t = if b then True else False

module Round_trippable = struct
  type t = T.t =
    | Null
    | True
    | False
    | Integer of i64
    | Float of float
    | String of string
    | String_with_context of
        { s : string
        ; context : String_context.t
        }
    | Path of File_path.Absolute.t
    | Attrs of attrs
    | List of T.t iarray
    | Lambda of lambda
    | Builtin of Builtin.t
    | Thunk of { mutable state : T.t Thunk.repr [@atomic] }

  let sexp_of_t = T.sexp_of_t

  (* Whether we generate each constructor. This is exhaustive so that adding a constructor
     forces a decision about it, which [Variants.fold] used to do, before [ppx_variants]
     stopped supporting [Integer]'s unboxed argument. *)
  let _generated : t -> bool = function
    | Null
    | True
    | False
    | Integer _
    | Float _
    | String _
    | Path _
    | Attrs _
    | List _
    | Thunk _ -> true
    (* Lambdas and builtins print in ways which can't be parsed, and string context isn't
       printed *)
    | String_with_context _ | Lambda _ | Builtin _ -> false
  ;;

  let quickcheck_shrinker = Base_quickcheck.Shrinker.atomic

  let path_generator =
    let open Base_quickcheck.Generator in
    let open Let_syntax in
    let component =
      string_non_empty_of
        (of_list
           (String.to_list
              "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789._-+"))
      |> filter ~f:(fun s -> not (String.equal s "." || String.equal s ".."))
    in
    let%map components = list_non_empty component in
    File_path.Absolute.of_string ("/" ^ String.concat ~sep:"/" components)
  ;;

  let quickcheck_generator =
    let open Base_quickcheck.Generator in
    let leaves =
      [ return Null
      ; map bool ~f:of_bool
      ; (* Negative numbers print like [-1], which isn't a literal, so can't be parsed in
           a list *)
        map (Int64.gen_incl 0L Int64.max_value) ~f:(fun i -> Integer (I64.unbox i))
      ; (* Floats print with 6 significant digits, and without a decimal point if they're
           whole, so only floats like these round-trip *)
        map (int_inclusive 0 9999) ~f:(fun n -> Float (Float.of_int n +. 0.5))
      ; map
          (string_of (filter char ~f:(fun c -> not (Char.equal c '\000'))))
          ~f:(fun s -> String s)
      ; map path_generator ~f:(fun p -> Path p)
      ]
    in
    let nodes sub =
      [ map
          (map_t_m (module Ident) Ident.quickcheck_generator sub)
          ~f:(fun attrs -> Attrs #{ attrs; origin = Unknown })
      ; map (list sub) ~f:(fun l -> List (Iarray.of_list l))
      ; map sub ~f:(fun v -> Thunk { state = Thunk.computed v })
      ]
    in
    recursive_union leaves ~f:nodes
  ;;
end

(* A non-empty attrset or list that has already been printed is printed as [«repeated»],
   which also stops cyclic values being printed forever. Values are the same if they're
   physically equal. They can't be looked up by address, since the GC moves them, so
   they're grouped by size, and an attrset's first name. *)
let to_string_compound (par : Parallel.t @ local) t =
  let buf = Buffer.create 64 in
  let seen_attrs = Hashtbl.create (module Int) in
  let seen_lists = Hashtbl.create (module Int) in
  let already_seen table ~key value =
    if List.exists (Hashtbl.find_multi table key) ~f:(fun seen -> phys_equal seen value)
    then true
    else (
      Hashtbl.add_multi table ~key ~data:value;
      false)
  in
  let rec add t =
    match scalar_to_string t with
    | This s -> Buffer.add_string buf s
    | Null ->
      (match t with
       | Thunk _ -> add (force par t)
       | Attrs #{ attrs; origin = _ } ->
         if Map.is_empty attrs
         then Buffer.add_string buf "{ }"
         else if already_seen
                   seen_attrs
                   ~key:
                     (Map.length attrs
                      lxor String.hash (Ident.name (fst (Map.min_elt_exn attrs))))
                   attrs
         then Buffer.add_string buf "«repeated»"
         else (
           Buffer.add_string buf "{ ";
           Map.iteri attrs ~f:(fun ~key ~data ->
             Buffer.add_string buf (Ident.to_string key);
             Buffer.add_string buf " = ";
             add data;
             Buffer.add_string buf "; ");
           Buffer.add_char buf '}')
       | List l ->
         if Iarray.is_empty l
         then Buffer.add_string buf "[ ]"
         else if already_seen seen_lists ~key:(Iarray.length l) l
         then Buffer.add_string buf "«repeated»"
         else (
           Buffer.add_char buf '[';
           Iarray.iter l ~f:(fun v ->
             Buffer.add_char buf ' ';
             add v);
           Buffer.add_string buf " ]")
       | _ -> assert false)
  in
  add t;
  Buffer.contents buf
;;

let to_string par t =
  match scalar_to_string t with
  | This s -> s
  | Null -> to_string_compound par t
;;

module Coercion_kind = struct
  type t =
    { strong : bool
    ; import_paths : bool
    }
  [@@deriving sexp_of]

  let for_string_interpolation = { strong = false; import_paths = true }
  let without_importing_paths = { strong = false; import_paths = false }
  let for_to_string = { strong = true; import_paths = false }
end

let error_on_function_equality = Dynamic.make false
let empty_attrs = Attrs #{ attrs = Ident.Map.empty; origin = Unknown }

let is_null par v =
  match recursive_force par v with
  | Null -> true
  | _ -> false
;;

(* Nix's [EvalState::isDerivation]: whether [attrs] has [type = "derivation"] *)
let is_derivation par attrs =
  match Map.find_or_null attrs Ident.Predef.type_ with
  | Null -> false
  | This type_ ->
    (match recursive_force par type_ with
     | String s | String_with_context { s; context = _ } -> String.equal s "derivation"
     | _ -> false)
;;

let rec equal par ~loc a b =
  match a, b with
  | Thunk _, _ -> equal par ~loc (force par a) b
  | _, Thunk _ -> equal par ~loc a (force par b)
  | Null, Null -> true
  | Null, _ -> false
  | True, True | False, False -> true
  | (True | False), _ -> false
  | Integer i1, Integer i2 -> I64.equal i1 i2
  (* Integers and floats are compared by value *)
  | Integer i, Float f | Float f, Integer i -> Float.equal (float_of_i64 i) f
  | Integer _, _ -> false
  | Float f1, Float f2 -> [%equal: float] f1 f2
  | Float _, _ -> false
  | ( (String s1 | String_with_context { s = s1; context = _ })
    , (String s2 | String_with_context { s = s2; context = _ }) ) ->
    [%equal: string] s1 s2
  | (String _ | String_with_context _), _ -> false
  | Path p1, Path p2 -> File_path.Absolute.equal p1 p2
  | Path _, _ -> false
  | Attrs #{ attrs = a1; origin = _ }, Attrs #{ attrs = a2; origin = _ } ->
    (* Derivations are equal if their outputs are, which also avoids comparing their
       cyclic attributes *)
    (match
       #( Map.find_or_null a1 Ident.Predef.out_path
        , Map.find_or_null a2 Ident.Predef.out_path )
     with
     | #(This out1, This out2) when is_derivation par a1 && is_derivation par a2 ->
       equal par ~loc out1 out2
     | _ ->
       Map.length a1 = Map.length a2
       && (Map.for_alli a1 ~f:(fun ~key ~data ->
             match Map.find_or_null a2 key with
             | Null -> false
             | This data2 -> equal_or_same par ~loc data data2)
       [@nontail]))
  | Attrs _, _ -> false
  | List l1, List l2 ->
    Iarray.length l1 = Iarray.length l2
    && (Iarray.for_alli l1 ~f:(fun i v1 -> equal_or_same par ~loc v1 (Iarray.get l2 i))
    [@nontail])
  | List _, _ -> false
  | (Lambda _ | Builtin _), (Lambda _ | Builtin _)
    when Dynamic.get error_on_function_equality ->
    Diagnostic.raise
      ~loc
      ~notes:[ describe_for_note a; describe_for_note b ]
      "comparing functions for equality, which can give a different result than nix"
  | (Lambda _ | Builtin _), _ -> false

(* Compared before forcing, as forcing different thunks can give the same object: in
   [[ s.f ] == [ s.f ]], the elements are different thunks, so they aren't the same, even
   though both evaluate to the same function *)
(* TODO(aspen): remove this; this is the thing that gives C++nix's cursed function
   equality semantics. but we currently need it to get anywhere evaluating nixpkgs :( *)
and equal_or_same par ~loc a b = phys_equal a b || equal par ~loc a b

let to_bool_exn par ~loc t =
  let v = recursive_force par t in
  match to_bool v with
  | This b -> b
  | Null -> type_error ~loc ~expected:"a Boolean" v
;;

let to_int_exn par ~loc t =
  match recursive_force par t with
  | Integer i ->
    (match I64.to_int i with
     | Some i -> i
     | None ->
       Diagnostic.raise ~loc [%string "integer %{I64.to_string i} is out of range"])
  | v -> type_error ~loc ~expected:"an integer" v
;;

let to_list_exn par ~loc t =
  match recursive_force par t with
  | List l -> l
  | v -> type_error ~loc ~expected:"a list" v
;;

let to_attrs_exn par ~loc t =
  match recursive_force par t with
  | Attrs attrs -> attrs
  | v ->
    (match type_error ~loc ~expected:"a set" v with
     | (_ : Nothing.t) -> .)
;;

let force_attrs_exn par ~loc t =
  match recursive_force par t with
  | Attrs _ as v -> v
  | v -> type_error ~loc ~expected:"a set" v
;;

let to_path_exn par ~loc t =
  match recursive_force par t with
  | Path p -> p
  | v -> type_error ~loc ~expected:"a path" v
;;

let check_function_exn par ~loc t =
  let v = recursive_force par t in
  if not (is_callable v) then type_error ~loc ~expected:"a function" v
;;

let check_string_exn par ~loc t = ignore (string_exn par ~loc t : string)
