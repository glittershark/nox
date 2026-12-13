open! Core
open Expect_test_helpers_core
module Ident = Nox.Ident

let%expect_test "[Id_table] agrees with [Map]" =
  let ident i = Ident.of_string ("y" ^ Int.to_string (i % 16)) in
  let%quick_test prop (entries : (int * int) list) (lookups : int list) =
    (* [Id_table.of_alist_exn] raises on duplicates, so keep the first of each *)
    let map =
      List.fold entries ~init:Ident.Map.empty ~f:(fun map (key, data) ->
        Map.update map (ident key) ~f:(function
          | Some existing -> existing
          | None -> data))
    in
    let id_table = Ident.Id_table.of_alist_exn (Map.to_alist map) in
    List.iter
      (List.map entries ~f:fst @ lookups)
      ~f:(fun key ->
        let key = ident key in
        require_equal
          (module struct
            type t = int option [@@deriving equal, sexp_of]
          end)
          (Ident.Id_table.find id_table key |> Or_null.to_option)
          (Map.find map key)
          ~message:(Ident.name key))
  in
  [%expect {| |}]
;;

let%expect_test "[Id_table.of_alist_exn] raises on duplicates" =
  let x = Ident.of_string "x" in
  require_does_raise (fun () -> Ident.Id_table.of_alist_exn [ x, 1; x, 2 ]);
  [%expect {| ("Ident.Id_table.of_alist_exn: duplicate" (key x)) |}]
;;
