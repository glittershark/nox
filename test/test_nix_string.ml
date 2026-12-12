open! Core
open! Expect_test_helpers_core
module Nix_string = Nox.Nix_string

let string_of_length n =
  String.init n ~f:(fun i -> Char.of_int_exn (Char.to_int 'a' + (i % 26)))
;;

let check_round_trip s =
  let context = Nix_string.Context.of_list [ s ] in
  let t = Nix_string.of_string ~context s in
  require_equal (module String) (Nix_string.to_string t) s;
  require_equal (module Int) (Nix_string.length t) (String.length s);
  require_equal
    (module struct
      type t = string list [@@deriving equal, sexp_of]
    end)
    (Nix_string.context t
     |> Or_null.to_option
     |> Option.value_map ~default:[] ~f:Nix_string.Context.to_list)
    [ s ];
  String.iteri s ~f:(fun i c -> require_equal (module Char) (Nix_string.unsafe_get t i) c)
;;

let%expect_test "round trip, around word boundaries" =
  for n = 0 to 40 do
    check_round_trip (string_of_length n)
  done;
  [%expect {| |}]
;;

let%expect_test "round trip, too big for the minor heap" =
  check_round_trip (string_of_length 5_000);
  check_round_trip (string_of_length 1_000_000);
  [%expect {| |}]
;;

let%expect_test "no context" =
  let t = Nix_string.of_string "abc" in
  print_s [%sexp (Or_null.is_null (Nix_string.context t) : bool)];
  [%expect {| true |}]
;;

let%expect_test "concat, sub, equal and compare match string's" =
  let strings = List.init 20 ~f:string_of_length @ [ "b"; "ab"; "abd"; "\000"; "" ] in
  List.iter strings ~f:(fun a ->
    List.iter strings ~f:(fun b ->
      let na = Nix_string.of_string a in
      let nb = Nix_string.of_string b in
      require_equal
        (module String)
        (Nix_string.to_string (Nix_string.concat na nb))
        (a ^ b);
      require_equal (module Bool) (Nix_string.equal na nb) (String.equal a b);
      require_equal
        (module Int)
        (Nix_string.compare na nb)
        (Int.sign (String.compare a b) |> Sign.to_int)));
  let t = Nix_string.of_string "hello world" in
  print_endline (Nix_string.to_string (Nix_string.sub t ~pos:6 ~len:5));
  [%expect {| world |}];
  require_does_raise (fun () -> Nix_string.sub t ~pos:7 ~len:5);
  [%expect {| (Invalid_argument Nix_string.sub) |}]
;;

(* Contexts are found by the GC through the strings' first fields, and the bytes survive
   being moved: from the minor heap, and by compaction *)
let%expect_test "strings and their contexts survive the GC" =
  let n = 100_000 in
  let make i =
    let s = Int.to_string i ^ string_of_length (i % 50) in
    (* A fresh context, so that only the string keeps it alive *)
    Nix_string.of_string ~context:(Nix_string.Context.of_list [ s ^ "!" ]) s
  in
  let strings = Array.init n ~f:make in
  Gc.minor ();
  Gc.full_major ();
  (* Garbage in between, so compaction moves things *)
  for i = 0 to n do
    ignore (Sys.opaque_identity (make i) : Nix_string.t)
  done;
  Gc.compact ();
  Array.iteri strings ~f:(fun i t ->
    let s = Int.to_string i ^ string_of_length (i % 50) in
    if not (String.equal (Nix_string.to_string t) s)
    then print_cr [%message "wrong bytes" (i : int)];
    match Nix_string.context t with
    | This context
      when [%equal: string list] (Nix_string.Context.to_list context) [ s ^ "!" ] -> ()
    | _ -> print_cr [%message "wrong context" (i : int)]);
  [%expect {| |}]
;;
