(* Compares representations of Nix strings in a value type:

   - [Plain]: today's [String of string], with no context
   - [Field]: [String of { s : string; context }], a second field for the context
   - [Flex]: [Nix_string.t], the context and the bytes in one mixed block

   For each operation, prints nanoseconds and minor-heap words allocated per operation. *)

open! Core
module Nix_string = Nox.Nix_string

type plain =
  | P_int of int
  | P_string of string

type field =
  | F_int of int
  | F_string of
      { s : string
      ; context : Nix_string.Context.t or_null
      }

let iterations = 10_000_000
let n_inputs = 1024

let bench name ~f =
  (* Warm up, then measure *)
  for i = 0 to (iterations / 10) - 1 do
    f i
  done;
  Gc.full_major ();
  let words_before = Gc.minor_words () in
  let start = Time_ns.now () in
  for i = 0 to iterations - 1 do
    f i
  done;
  let elapsed = Time_ns.diff (Time_ns.now ()) start in
  let words = Gc.minor_words () - words_before in
  printf
    "  %-28s %6.1f ns  %5.1f words\n%!"
    name
    (Time_ns.Span.to_ns elapsed /. Float.of_int iterations)
    (Float.of_int words /. Float.of_int iterations)
;;

let run ~len =
  printf "strings of length %d:\n" len;
  let strings =
    Array.init n_inputs ~f:(fun i ->
      String.init len ~f:(fun j -> Char.of_int_exn (Char.to_int 'a' + ((i + j) % 26))))
  in
  (* Equal but not physically equal, for equality checks that have to look at every
     byte *)
  let copies = Array.map strings ~f:(fun s -> Bytes.to_string (Bytes.of_string s)) in
  let plain = Array.map strings ~f:(fun s -> P_string s) in
  let plain_copies = Array.map copies ~f:(fun s -> P_string s) in
  let field = Array.map strings ~f:(fun s -> F_string { s; context = Null }) in
  let flex = Array.map strings ~f:(fun s -> Nix_string.of_string s) in
  let flex_copies = Array.map copies ~f:(fun s -> Nix_string.of_string s) in
  let get a i = Array.unsafe_get a (i land (n_inputs - 1)) in
  let sink x = ignore (Sys.opaque_identity x) in
  let plain_s = function
    | P_string s -> s
    | P_int _ -> assert false
  in
  let field_s = function
    | F_string { s; _ } -> s
    | F_int _ -> assert false
  in
  bench "concat: plain" ~f:(fun i ->
    sink (P_string (plain_s (get plain i) ^ plain_s (get plain (i + 1)))));
  bench "concat: field" ~f:(fun i ->
    sink
      (F_string { s = field_s (get field i) ^ field_s (get field (i + 1)); context = Null }));
  bench "concat: flex" ~f:(fun i ->
    sink (Nix_string.concat (get flex i) (get flex (i + 1))));
  bench "equal: plain" ~f:(fun i ->
    sink (String.equal (plain_s (get plain i)) (plain_s (get plain_copies i))));
  bench "equal: flex" ~f:(fun i -> sink (Nix_string.equal (get flex i) (get flex_copies i)));
  bench "compare: plain" ~f:(fun i ->
    sink (String.compare (plain_s (get plain i)) (plain_s (get plain (i + 1)))));
  bench "compare: flex" ~f:(fun i ->
    sink (Nix_string.compare (get flex i) (get flex (i + 1))));
  bench "length: plain" ~f:(fun i -> sink (String.length (plain_s (get plain i))));
  bench "length: flex" ~f:(fun i -> sink (Nix_string.length (get flex i)));
  (* Making a value from an OCaml string, e.g. a literal or a builtin's result *)
  bench "of OCaml string: plain" ~f:(fun i -> sink (P_string (get strings i)));
  bench "of OCaml string: field" ~f:(fun i ->
    sink (F_string { s = get strings i; context = Null }));
  bench "of OCaml string: flex" ~f:(fun i -> sink (Nix_string.of_string (get strings i)));
  (* Passing to a library that takes an OCaml string, e.g. [Re] or a file path *)
  bench "to OCaml string: plain" ~f:(fun i -> sink (plain_s (get plain i)));
  bench "to OCaml string: flex" ~f:(fun i -> sink (Nix_string.to_string (get flex i)));
  ignore (Sys.opaque_identity (P_int 0, F_int 0) : plain * field)
;;

let () = List.iter [ 8; 32; 256 ] ~f:(fun len -> run ~len)
