open! Core
open! Ox
open Expect_test_helpers_core
module String_context = Nox.Value.String_context

let store_path name =
  Nox.Store_path.of_string_exn [%string "/nix/store/%{String.make 32 '0'}-%{name}"]
;;

let opaque name : String_context.Element.t = Opaque { path = store_path name }
let context names = String_context.of_list (List.map names ~f:opaque)

let elements : String_context.t or_null -> String_context.Element.t list = function
  | Null -> []
  | This t -> Iarray.to_list (String_context.elements t)
;;

let same_object (t1 : String_context.t or_null) (t2 : String_context.t or_null) =
  match #(t1, t2) with
  | #(This t1, This t2) -> phys_equal t1 t2
  | #(Null, _) | #(_, Null) -> false
;;

(* [union_or_null] of two contexts calls [union] *)
let test_union t1 t2 =
  let union = String_context.union_or_null t1 t2 in
  print_s
    [%message
      ""
        ~union:(elements union : String_context.Element.t list)
        ~same_as_t1:(same_object union t1 : bool)
        ~same_as_t2:(same_object union t2 : bool)]
;;

let%expect_test "[union_or_null]" =
  test_union (context []) (context [ "a" ]);
  [%expect
    {|
    ((union ((Opaque (path /nix/store/00000000000000000000000000000000-a))))
     (same_as_t1 false)
     (same_as_t2 true))
    |}];
  test_union (context [ "a" ]) (context []);
  [%expect
    {|
    ((union ((Opaque (path /nix/store/00000000000000000000000000000000-a))))
     (same_as_t1 true)
     (same_as_t2 false))
    |}];
  test_union (context [ "a"; "c" ]) (context [ "b"; "d" ]);
  [%expect
    {|
    ((union (
       (Opaque (path /nix/store/00000000000000000000000000000000-a))
       (Opaque (path /nix/store/00000000000000000000000000000000-b))
       (Opaque (path /nix/store/00000000000000000000000000000000-c))
       (Opaque (path /nix/store/00000000000000000000000000000000-d))))
     (same_as_t1 false)
     (same_as_t2 false))
    |}];
  test_union (context [ "a"; "b"; "c" ]) (context [ "b"; "c"; "d"; "e" ]);
  [%expect
    {|
    ((union (
       (Opaque (path /nix/store/00000000000000000000000000000000-a))
       (Opaque (path /nix/store/00000000000000000000000000000000-b))
       (Opaque (path /nix/store/00000000000000000000000000000000-c))
       (Opaque (path /nix/store/00000000000000000000000000000000-d))
       (Opaque (path /nix/store/00000000000000000000000000000000-e))))
     (same_as_t1 false)
     (same_as_t2 false))
    |}];
  test_union (context [ "a"; "b"; "c" ]) (context [ "b" ]);
  [%expect
    {|
    ((union (
       (Opaque (path /nix/store/00000000000000000000000000000000-a))
       (Opaque (path /nix/store/00000000000000000000000000000000-b))
       (Opaque (path /nix/store/00000000000000000000000000000000-c))))
     (same_as_t1 true)
     (same_as_t2 false))
    |}];
  test_union (context [ "b" ]) (context [ "a"; "b"; "c" ]);
  [%expect
    {|
    ((union (
       (Opaque (path /nix/store/00000000000000000000000000000000-a))
       (Opaque (path /nix/store/00000000000000000000000000000000-b))
       (Opaque (path /nix/store/00000000000000000000000000000000-c))))
     (same_as_t1 false)
     (same_as_t2 true))
    |}];
  test_union (context [ "a"; "b" ]) (context [ "a"; "b" ]);
  [%expect
    {|
    ((union (
       (Opaque (path /nix/store/00000000000000000000000000000000-a))
       (Opaque (path /nix/store/00000000000000000000000000000000-b))))
     (same_as_t1 true)
     (same_as_t2 false))
    |}]
;;

let%expect_test "[union_or_null] is [of_list] of both contexts' elements" =
  (* Names from a small set, so the contexts overlap *)
  let context ints = context (List.map ints ~f:(fun i -> Int.to_string (i % 8))) in
  let%quick_test prop (ints1 : int list) (ints2 : int list) =
    require_equal
      (module struct
        type t = String_context.Element.t list [@@deriving equal, sexp_of]
      end)
      (elements (String_context.union_or_null (context ints1) (context ints2)))
      (elements (context (ints1 @ ints2)))
  in
  [%expect {| |}]
;;

let%expect_test "[union_or_null] of large contexts with shared elements" =
  (* Up to 64 elements each, and the same element objects are used in both contexts *)
  let shared = Array.init 64 ~f:(fun i -> opaque (Int.to_string i)) in
  let context ints =
    String_context.of_list (List.map ints ~f:(fun i -> shared.(i % 64)))
  in
  let%quick_test prop (ints1 : int list) (ints2 : int list) =
    require_equal
      (module struct
        type t = String_context.Element.t list [@@deriving equal, sexp_of]
      end)
      (elements (String_context.union_or_null (context ints1) (context ints2)))
      (elements (context (ints1 @ ints2)))
  in
  [%expect {| |}]
;;

let%expect_test "[of_by_path] is [of_list] of the same elements, and inverts [by_path]" =
  (* Paths and outputs from small sets, so that they repeat, in any order *)
  let path i = store_path (Int.to_string (i % 4)) in
  let output i = [%string "out%{i % 3#Int}"] in
  let%quick_test prop (paths : (int * bool * bool * int list) list) =
    let by_path =
      Iarray.of_list_map paths ~f:(fun (p, opaque, drv_deep, outputs) ->
        { String_context.By_path.path = path p
        ; opaque
        ; drv_deep
        ; outputs = Iarray.of_list_map outputs ~f:output
        })
    in
    let context = String_context.of_by_path by_path in
    let expected =
      List.concat_map paths ~f:(fun (p, opaque, drv_deep, outputs) ->
        let path = path p in
        (if opaque then [ String_context.Element.Opaque { path } ] else [])
        @ (if drv_deep
           then [ String_context.Element.Drv_deep { drv_path = path } ]
           else [])
        @ List.map outputs ~f:(fun o ->
          String_context.Element.Built { drv_path = path; output = output o }))
    in
    require_equal
      (module struct
        type t = String_context.Element.t list [@@deriving equal, sexp_of]
      end)
      (elements context)
      (elements (String_context.of_list expected));
    match context with
    | Null -> ()
    | This context ->
      require_equal
        (module struct
          type t = String_context.Element.t list [@@deriving equal, sexp_of]
        end)
        (elements (String_context.of_by_path (String_context.by_path context)))
        (elements (This context))
  in
  [%expect {| |}]
;;
