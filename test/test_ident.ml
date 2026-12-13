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

let%expect_test "[compare] agrees with [String.compare] on names" =
  let check a b =
    require_equal
      (module Int)
      (Int.sign (Ident.compare (Ident.of_string a) (Ident.of_string b)) |> Sign.to_int)
      (Int.sign (String.compare a b) |> Sign.to_int)
      ~message:(Sexp.to_string [%sexp (a : string), (b : string)])
  in
  let%quick_test prop (a : string) (b : string) = check a b in
  (* Names that only differ after their 7-byte prefixes, or in padding *)
  List.iter
    [ "abcdefgh", "abcdefgi"
    ; "abcdefg", "abcdefgh"
    ; "a", "a\000"
    ; "a\000", "a\000\000"
    ; "", "\000"
    ; "\255", "a"
    ; "python3Packages", "python311Packages"
    ]
    ~f:(fun (a, b) ->
      check a b;
      check b a);
  [%expect {| |}]
;;
