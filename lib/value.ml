open! Core
open! Ox
open! Import

type lambda = Types.lambda =
  { args : Ast.argument iarray
  ; body : (Ast.expr[@sexp.opaque])
  ; env : Types.env
  }
[@@deriving sexp_of]

let quickcheck_observer_lambda = Quickcheck.Observer.singleton ()
let quickcheck_shrinker_lambda = Quickcheck.Shrinker.empty ()

module T = struct
  type t = Types.value =
    | Null
    | Bool of bool
    | Integer of i64
    | Float of (float[@quickcheck.generator Float.gen_normal])
    | String of string (* TODO: context *)
    | Path of File_path.Absolute.t
    | Attrs of attrs
    | List of t iarray
    | Lambda of lambda [@quickcheck.do_not_generate]
    | Builtin of Builtin.t [@quickcheck.do_not_generate]
    | Thunk of t Parallel.Lazy.t
  [@@deriving sexp_of, quickcheck]

  and attrs = Types.attrs = { attrs : t Map.M(Ident).t }
  [@@unboxed] [@@deriving sexp_of, quickcheck ~portable]
end

include T

module Attrs = struct
  type t = Types.attrs = { attrs : T.t Map.M(Ident).t }
  [@@unboxed] [@@deriving sexp_of ~portable, quickcheck ~portable]

  let empty = { attrs = Ident.Map.empty }
  let of_alist_exn alist = { attrs = Ident.Map.of_alist_exn alist }
end

module Lambda = struct
  type t = Types.lambda =
    { args : Ast.argument iarray
    ; body : (Ast.expr[@sexp.opaque])
    ; env : Types.env
    }
  [@@deriving sexp_of]

  let sexp_of_t = sexp_of_lambda
end

let force par : t -> t = function
  | Thunk lzy -> Parallel.Lazy.force par lzy
  | t -> t
;;

let rec recursive_force par : t -> t = function
  | Thunk lzy -> Parallel.Lazy.force par lzy |> recursive_force par
  | t -> t
;;

let rec deep_force par : t -> t = function
  | Thunk lzy -> Parallel.Lazy.force par lzy |> deep_force par
  | List vs ->
    vs
    |> Parallel.Arrays.Iarray.of_iarray
    |> Parallel.Arrays.Iarray.map par ~f:(fun par v -> deep_force par v)
    |> Parallel.Arrays.Iarray.to_iarray
    |> List
  | Attrs { attrs } ->
    Attrs
      { attrs =
          Parallel.Map.map par attrs ~f:(fun par ~key:_ ~data -> deep_force par data)
      }
  | t -> t
;;

let overflow ~verb ~op i1 i2 : unit =
  raise_s
    [%message
      [%string
        "integer overflow in %{verb} %{I64.to_string i1} %{op} %{I64.to_string i2}"]]
;;

(* Integer arithmetic which, like nix's, raises on overflow instead of wrapping *)
module Checked = struct
  open I64.O

  let add i1 i2 =
    let res = i1 + i2 in
    (* Overflow iff the operands have the same sign, and the result has the other one *)
    if Bool.equal (i1 >= #0L) (i2 >= #0L) && not (Bool.equal (res >= #0L) (i1 >= #0L))
    then overflow ~verb:"adding" ~op:"+" i1 i2;
    res
  ;;

  let sub i1 i2 =
    let res = i1 - i2 in
    if (not (Bool.equal (i1 >= #0L) (i2 >= #0L)))
       && not (Bool.equal (res >= #0L) (i1 >= #0L))
    then overflow ~verb:"subtracting" ~op:"-" i1 i2;
    res
  ;;

  let mul i1 i2 =
    let res = i1 * i2 in
    if i1 <> #0L
       && ((i1 = I64.minus_one && i2 = I64.min_value)
           || (i2 = I64.minus_one && i1 = I64.min_value)
           || res / i1 <> i2)
    then overflow ~verb:"multiplying" ~op:"*" i1 i2;
    res
  ;;

  let div i1 i2 =
    if i1 = I64.min_value && i2 = I64.minus_one
    then overflow ~verb:"dividing" ~op:"/" i1 i2;
    i1 / i2
  ;;
end

let float_of_i64 i = Float_u.to_float (I64.to_f64 i)

(* Arithmetic on two numbers: integers if both are integers, otherwise floats *)
let arith par v1 v2 ~op ~int ~float : t =
  match #(recursive_force par v1, recursive_force par v2) with
  | #(Integer i1, Integer i2) -> Integer (int i1 i2)
  | #(Integer i1, Float f2) -> Float (float (float_of_i64 i1) f2)
  | #(Float f1, Integer i2) -> Float (float f1 (float_of_i64 i2))
  | #(Float f1, Float f2) -> Float (float f1 f2)
  | #(v1, v2) ->
    raise_s [%message "Cannot do arithmetic on" (op : string) (v1 : t) (v2 : t)]
;;

let plus par v1 v2 =
  match #(recursive_force par v1, recursive_force par v2) with
  | #(String s1, String s2) -> String (s1 ^ s2)
  | #(v1, v2) -> arith par v1 v2 ~op:"+" ~int:Checked.add ~float:Float.( + )
;;

let minus par v1 v2 = arith par v1 v2 ~op:"-" ~int:Checked.sub ~float:Float.( - )
let mul par v1 v2 = arith par v1 v2 ~op:"*" ~int:Checked.mul ~float:Float.( * )

let div par v1 v2 =
  (* Like nix, dividing by zero is an error even for floats *)
  (match recursive_force par v2 with
   | Integer i when I64.equal i #0L -> raise_s [%message "division by zero"]
   | Float f when Float.equal f 0. -> raise_s [%message "division by zero"]
   | _ -> ());
  arith par v1 v2 ~op:"/" ~int:Checked.div ~float:Float.( / )
;;

let negate par v : t =
  (* Nix defines [-x] as [0 - x], so [-(0.0)] is [0.0], not [-0.0] *)
  match recursive_force par v with
  | Integer i -> Integer (Checked.sub #0L i)
  | Float f -> Float (0. -. f)
  | v -> raise_s [%message "Expected a number, but got:" ~_:(v : t)]
;;

(* Like nix's [CompareValues]: numbers, strings and paths compare in the obvious way, and
   lists compare lexicographically. *)
let rec less_than (par : Parallel.t @ local) v1 v2 =
  match #(recursive_force par v1, recursive_force par v2) with
  | #(Integer i1, Integer i2) -> I64.( < ) i1 i2
  | #(Float f1, Float f2) -> Float.( < ) f1 f2
  | #(Integer i1, Float f2) -> Float.( < ) (float_of_i64 i1) f2
  | #(Float f1, Integer i2) -> Float.( < ) f1 (float_of_i64 i2)
  | #(String s1, String s2) -> String.( < ) s1 s2
  | #(Path p1, Path p2) ->
    String.( < ) (File_path.Absolute.to_string p1) (File_path.Absolute.to_string p2)
  | #(List l1, List l2) ->
    let len1 = Iarray.length l1 in
    let len2 = Iarray.length l2 in
    let rec loop i =
      if i >= len2
      then false
      else if i >= len1
      then true
      else (
        let e1 = Iarray.unsafe_get l1 i in
        let e2 = Iarray.unsafe_get l2 i in
        if less_than par e1 e2
        then true
        else if less_than par e2 e1
        then false
        else loop (i + 1))
    in
    loop 0 [@nontail]
  | _ -> failwith "Cannot compare those things"
;;

let thunk f : t = Thunk (Parallel.Lazy.from_fun (fun par : t -> f par))

module Round_trippable = struct
  type t = T.t =
    | Null
    | Bool of bool
    | Integer of i64
    | Float of float
    | String of string
    | Path of File_path.Absolute.t
    | Attrs of attrs
    | List of T.t iarray
    | Lambda of lambda
    | Builtin of Builtin.t
    | Thunk of T.t Parallel.Lazy.t
  [@@deriving sexp_of]

  (* Whether we generate each constructor. This is exhaustive so that adding a constructor
     forces a decision about it, which [Variants.fold] used to do, before [ppx_variants]
     stopped supporting [Integer]'s unboxed argument. *)
  let _generated : t -> bool = function
    | Null | Bool _ | Integer _ | Float _ | String _ | Path _ | Attrs _ | List _ | Thunk _
      -> true
    (* Lambdas and builtins print in ways which can't be parsed *)
    | Lambda _ | Builtin _ -> false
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
      ; map bool ~f:(fun b -> Bool b)
      ; (* Negative numbers print like [-1], which (as in nix) isn't a literal, so can't
           be parsed in a list *)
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
          ~f:(fun attrs -> Attrs { attrs })
      ; map (list sub) ~f:(fun l -> List (Iarray.of_list l))
      ; map (Parallel.Lazy.quickcheck_generator sub) ~f:(fun l -> Thunk l)
      ]
    in
    recursive_union leaves ~f:nodes
  ;;
end

let rec to_string =
  let escape_string s =
    let out = Buffer.create (String.length s) in
    String.iter s ~f:(function
      | ('"' | '$' | '\\') as c ->
        Buffer.add_char out '\\';
        Buffer.add_char out c
      | '\n' -> Buffer.add_string out "\\n"
      | c -> Buffer.add_char out c);
    Buffer.contents out
  in
  fun par t ->
    match t with
    | Null -> "null"
    | Bool true -> "true"
    | Bool false -> "false"
    | Integer i -> I64.to_string i
    (* Like nix, which uses C++'s default stream formatting: [%g], with 6 significant
       digits. That prints NaN with its sign, which OCaml's [%g] doesn't. *)
    | Float f when Float.is_nan f -> if Float.ieee_negative f then "-nan" else "nan"
    | Float f -> sprintf "%g" f
    | String s ->
      let escaped = escape_string s in
      [%string {|"%{escaped}"|}]
    | Path p -> File_path.Absolute.to_string p
    | Attrs a ->
      String.concat
        [ "{ "
        ; Map.fold a.attrs ~init:"" ~f:(fun ~key ~data acc ->
            String.concat [ acc; Ident.to_string key; " = "; to_string par data; "; " ])
        ; "}"
        ]
    | List l ->
      String.concat
        [ "["
        ; Iarray.fold l ~init:"" ~f:(fun acc v -> acc ^ " " ^ to_string par v)
        ; " ]"
        ]
    | Builtin builtin -> [%string "«primop %{Builtin.name builtin#Ident}»"]
    | Lambda _ -> "<lambda>"
    | Thunk _ -> to_string par (force par t)
;;

module Coercion_kind = struct
  type t =
    { strong : bool
    ; import_paths : bool
    }
  [@@deriving sexp_of]

  let for_string_interpolation = { strong = false; import_paths = true }
  let for_to_string = { strong = true; import_paths = false }
end

let is_null par t =
  match recursive_force par t with
  | Null -> true
  | _ -> false
;;

let rec equal par a b =
  match a, b with
  | Thunk t1, _ -> equal par (Parallel.Lazy.force par t1) b
  | _, Thunk t2 -> equal par a (Parallel.Lazy.force par t2)
  | Null, Null -> true
  | Null, _ -> false
  | Bool b1, Bool b2 -> [%equal: bool] b1 b2
  | Bool _, _ -> false
  | Integer i1, Integer i2 -> I64.equal i1 i2
  (* Like nix, integers and floats are compared by value *)
  | Integer i, Float f | Float f, Integer i -> Float.equal (float_of_i64 i) f
  | Integer _, _ -> false
  | Float f1, Float f2 -> [%equal: float] f1 f2
  | Float _, _ -> false
  | String s1, String s2 -> [%equal: string] s1 s2
  | String _, _ -> false
  | Path p1, Path p2 -> File_path.Absolute.equal p1 p2
  | Path _, _ -> false
  | Attrs a1, Attrs a2 ->
    Map.length a1.attrs = Map.length a2.attrs
    && (Map.for_alli a1.attrs ~f:(fun ~key ~data ->
          match Map.find a2.attrs key with
          | None -> false
          | Some data2 -> equal par data data2)
    [@nontail])
  | Attrs _, _ -> false
  | List l1, List l2 ->
    Iarray.length l1 = Iarray.length l2
    && (Iarray.for_alli l1 ~f:(fun i v1 -> equal par v1 (Iarray.get l2 i)) [@nontail])
  | List _, _ -> false
  (* Functions are never equal, not even to themselves. *)
  | (Lambda _ | Builtin _), _ -> false
;;

let to_bool_exn par t =
  match recursive_force par t with
  | Bool b -> b
  | v -> raise_s [%message "Expected a boolean, but got:" ~_:(v : t)]
;;

let to_int_exn par t =
  match recursive_force par t with
  | Integer i ->
    (match I64.to_int i with
     | Some i -> i
     | None -> raise_s [%message "Integer out of range" ~_:(I64.to_string i : string)])
  | v -> raise_s [%message "Expected an integer, but got:" ~_:(v : t)]
;;

let to_list_exn par t =
  match recursive_force par t with
  | List l -> l
  | v -> raise_s [%message "Expected a list, but got:" ~_:(v : t)]
;;

let to_attrs_exn par t =
  match recursive_force par t with
  | Attrs attrs -> attrs
  | v -> raise_s [%message "Expected an attribute set, but got:" ~_:(v : t)]
;;

let to_path_exn par t =
  match recursive_force par t with
  | Path p -> p
  | v -> raise_s [%message "Expected a path, but got:" ~_:(v : t)]
;;
