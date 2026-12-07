open! Core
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
    | Integer of int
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

(* Arithmetic on two numbers: integers if both are integers, otherwise floats *)
let arith par v1 v2 ~op ~int ~float : t =
  match #(recursive_force par v1, recursive_force par v2) with
  | #(Integer i1, Integer i2) -> Integer (int i1 i2)
  | #(Integer i1, Float f2) -> Float (float (Float.of_int i1) f2)
  | #(Float f1, Integer i2) -> Float (float f1 (Float.of_int i2))
  | #(Float f1, Float f2) -> Float (float f1 f2)
  | #(v1, v2) ->
    raise_s [%message "Cannot do arithmetic on" (op : string) (v1 : t) (v2 : t)]
;;

let plus par v1 v2 =
  match #(recursive_force par v1, recursive_force par v2) with
  | #(String s1, String s2) -> String (s1 ^ s2)
  | #(v1, v2) -> arith par v1 v2 ~op:"+" ~int:( + ) ~float:Float.( + )
;;

let minus par v1 v2 = arith par v1 v2 ~op:"-" ~int:( - ) ~float:Float.( - )
let mul par v1 v2 = arith par v1 v2 ~op:"*" ~int:( * ) ~float:Float.( * )

let div par v1 v2 =
  (* Like nix, dividing by zero is an error even for floats *)
  (match recursive_force par v2 with
   | Integer 0 -> raise_s [%message "division by zero"]
   | Float f when Float.equal f 0. -> raise_s [%message "division by zero"]
   | _ -> ());
  arith par v1 v2 ~op:"/" ~int:( / ) ~float:Float.( / )
;;

(* Like nix's [CompareValues]: numbers, strings and paths compare in the obvious way, and
   lists compare lexicographically. *)
let rec less_than (par : Parallel.t @ local) v1 v2 =
  match #(recursive_force par v1, recursive_force par v2) with
  | #(Integer i1, Integer i2) -> i1 < i2
  | #(Float f1, Float f2) -> Float.( < ) f1 f2
  | #(Integer i1, Float f2) -> Float.( < ) (Float.of_int i1) f2
  | #(Float f1, Integer i2) -> Float.( < ) f1 (Float.of_int i2)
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
    | Integer of int
    | Float of float
    | String of string
    | Path of File_path.Absolute.t
    | Attrs of attrs
    | List of T.t iarray
    | Lambda of lambda
    | Builtin of Builtin.t
    | Thunk of T.t Parallel.Lazy.t
  [@@deriving variants ~fold, sexp_of]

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
    let leaf gen (leaves, nodes) (variant : _ Variant.t) =
      map gen ~f:variant.constructor :: leaves, nodes
    in
    let node gen (leaves, nodes) (variant : _ Variant.t) =
      leaves, (fun sub -> map (gen sub) ~f:variant.constructor) :: nodes
    in
    let leaves, nodes =
      Variants.fold
        ~init:([], [])
        ~null:(fun (leaves, nodes) variant -> return variant.constructor :: leaves, nodes)
        ~bool:(leaf bool)
          (* Negative numbers print like [-1], which (as in nix) isn't a literal, so can't
             be parsed in a list *)
        ~integer:(leaf (int_inclusive 0 Int.max_value))
          (* Floats print with 6 significant digits, and without a decimal point if
             they're whole, so only floats like these round-trip *)
        ~float:(leaf (map (int_inclusive 0 9999) ~f:(fun n -> Float.of_int n +. 0.5)))
        ~string:(leaf (string_of (filter char ~f:(fun c -> not (Char.equal c '\000')))))
        ~path:(leaf path_generator)
        ~attrs:
          (node (fun sub ->
             map
               (map_t_m (module Ident) Ident.quickcheck_generator sub)
               ~f:(fun attrs -> { attrs })))
        ~list:(node (fun sub -> map (list sub) ~f:Iarray.of_list))
          (* Lambdas and builtins print in ways which can't be parsed *)
        ~lambda:(fun acc _ -> acc)
        ~builtin:(fun acc _ -> acc)
        ~thunk:(node Parallel.Lazy.quickcheck_generator)
    in
    recursive_union leaves ~f:(fun sub -> List.map nodes ~f:(fun node -> node sub))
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
    | Integer i -> Int.to_string i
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
  | Integer i1, Integer i2 -> [%equal: int] i1 i2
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
  | Integer i -> i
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
