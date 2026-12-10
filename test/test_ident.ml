open! Core
open Expect_test_helpers_core
module Ident = Nox.Ident

let%expect_test "[Id_map] agrees with [Map]" =
  (* Names from a small set, so sets overwrite each other and lookups hit *)
  let ident i = Ident.of_string ("x" ^ Int.to_string (i % 16)) in
  let%quick_test prop (sets : (int * int) list) (lookups : int list) =
    let id_map, map =
      List.fold
        sets
        ~init:(Ident.Id_map.empty, Ident.Map.empty)
        ~f:(fun (id_map, map) (key, data) ->
          let key = ident key in
          Ident.Id_map.set id_map ~key ~data, Map.set map ~key ~data)
    in
    List.iter
      (List.map sets ~f:fst @ lookups)
      ~f:(fun key ->
        let key = ident key in
        require_equal
          (module struct
            type t = int option [@@deriving equal, sexp_of]
          end)
          (Ident.Id_map.find id_map key |> Or_null.to_option)
          (Map.find map key)
          ~message:(Ident.name key))
  in
  [%expect {| |}]
;;
