open! Core
module String_context = Nox.Value.String_context

(* Store paths with realistic hashes, so comparing them costs what it does in nixpkgs:
   they share the [/nix/store/] prefix and differ in the hash *)
let store_path_string i =
  let hash =
    String.init 32 ~f:(fun j -> "0123456789abcdfghijklmnpqrsvwxyz".[((i * 7) + j) % 32])
  in
  [%string "/nix/store/%{hash}-package-%{i#Int}"]
;;

let store_path i = Nox.Store_path.of_string_exn (store_path_string i)

let of_elements elements =
  match String_context.of_list elements with
  | This t -> t
  | Null -> assert false
;;

(* In evaluation, contexts that are merged usually share their element objects, since they
   come from the same derivations' strings *)
let shared =
  Array.init 64 ~f:(fun i : String_context.Element.t -> Opaque { path = store_path i })
;;

let context ints = of_elements (List.map ints ~f:(fun i -> shared.(i)))

(* Equal elements that are different objects *)
let unshared_context ints =
  of_elements
    (List.map ints ~f:(fun i : String_context.Element.t -> Opaque { path = store_path i }))
;;

module%bench Union = struct
  let one = context [ 0 ]
  let other = context [ 1 ]
  let three = context [ 0; 1; 2 ]
  let evens = context (List.init 8 ~f:(fun i -> 2 * i))
  let halves = context (List.init 8 ~f:(fun i -> i + 4))
  let large_evens = context (List.init 24 ~f:(fun i -> 2 * i))
  let large_halves = context (List.init 24 ~f:(fun i -> i + 12))
  let%bench "the same context" = String_context.union one one
  let%bench "a subset" = String_context.union three one
  let%bench "disjoint singletons" = String_context.union one other
  let%bench "overlapping, 8 elements each" = String_context.union evens halves

  let%bench "overlapping, 24 elements each" =
    String_context.union large_evens large_halves
  ;;
end

module%bench Union_unshared = struct
  let one = unshared_context [ 0 ]
  let three = unshared_context [ 0; 1; 2 ]
  let evens = unshared_context (List.init 8 ~f:(fun i -> 2 * i))
  let halves = unshared_context (List.init 8 ~f:(fun i -> i + 4))
  let%bench "a subset" = String_context.union three one
  let%bench "overlapping, 8 elements each" = String_context.union evens halves
end

module%bench Union_or_null = struct
  let one = context [ 0 ]
  let%bench "no context" = String_context.union_or_null (This one) Null

  (* Folding over the contexts of many strings, like interpolation and [concatStringsSep]
     do. In nixpkgs these mostly refer to the same few derivations. *)
  let many = Array.init 100 ~f:(fun i -> context [ i % 3 ])
  let many_unshared = Array.init 100 ~f:(fun i -> unshared_context [ i % 3 ])

  let%bench "fold over 100 strings from 3 derivations" =
    Array.fold many ~init:Null ~f:(fun acc t -> String_context.union_or_null acc (This t))
  ;;

  let%bench "fold over 100 strings from 3 derivations, unshared" =
    Array.fold many_unshared ~init:Null ~f:(fun acc t ->
      String_context.union_or_null acc (This t))
  ;;
end

(* The same, through the evaluator *)
module%bench Eval = struct
  let env =
    Nox.Env.create
      ~directory:(File_path.Absolute.of_string "/")
      ~store:(Nox.Store.read_only ())
    |> Nox.Env.with_builtins
  ;;

  let concat_expr ~with_context =
    let s =
      if with_context
      then
        [%string
          {|builtins.appendContext "x" { "%{store_path_string 0}" = { path = true; }; }|}]
      else {|"x"|}
    in
    Nox.Parser.parse_string
      [%string
        {|let s = %{s}; in builtins.concatStringsSep "" (builtins.genList (i: "${s}/bin:${s}/lib") 100)|}]
  ;;

  let without_context = concat_expr ~with_context:false
  let with_context = concat_expr ~with_context:true

  let%bench "interpolate 100 strings without context" =
    Nox.Value.recursive_force
      Parallel.sequential
      (Nox.eval Parallel.sequential ~env without_context)
  ;;

  let%bench "interpolate 100 strings with context" =
    Nox.Value.recursive_force
      Parallel.sequential
      (Nox.eval Parallel.sequential ~env with_context)
  ;;

  (* [concatStringsSep] over a large list of strings with context from a few derivations,
     to see whether folding their contexts matters *)
  let large_concat_expr ~with_context =
    let strings =
      if with_context
      then
        List.init 3 ~f:(fun i ->
          [%string
            {|(builtins.appendContext "x" { "%{store_path_string i}" = { path = true; }; })|}])
        |> String.concat ~sep:" "
      else {|"x" "y" "z"|}
    in
    Nox.Parser.parse_string
      [%string
        {|let xs = [ %{strings} ]; in builtins.concatStringsSep "" (builtins.genList (i: builtins.elemAt xs (i - i / 3 * 3)) 10000)|}]
  ;;

  let large_without_context = large_concat_expr ~with_context:false
  let large_with_context = large_concat_expr ~with_context:true

  let%bench "concatStringsSep over 10000 strings without context" =
    Nox.Value.recursive_force
      Parallel.sequential
      (Nox.eval Parallel.sequential ~env large_without_context)
  ;;

  let%bench "concatStringsSep over 10000 strings with context" =
    Nox.Value.recursive_force
      Parallel.sequential
      (Nox.eval Parallel.sequential ~env large_with_context)
  ;;

  (* Only created when running benchmarks, so that loading the library (as [dune test]
     does) doesn't spawn workers *)
  let scheduler =
    match Sys.getenv "BENCHMARKS_RUNNER" with
    | Some "TRUE" -> This (Parallel_scheduler.scheduler ())
    | _ -> Null
  ;;

  let eval_in_parallel expr =
    match scheduler with
    | Null -> assert false
    | This scheduler ->
      Parallel_scheduler.parallel scheduler (fun par _ ->
        Nox.Value.recursive_force par (Nox.eval par ~env expr) |> ignore)
  ;;

  let%bench "concatStringsSep over 10000 strings without context, in parallel" =
    eval_in_parallel large_without_context
  ;;

  let%bench "concatStringsSep over 10000 strings with context, in parallel" =
    eval_in_parallel large_with_context
  ;;
end

module%bench Get_context = struct
  let env =
    Nox.Env.create
      ~directory:(File_path.Absolute.of_string "/")
      ~store:(Nox.Store.read_only ())
    |> Nox.Env.with_builtins
  ;;

  (* A string with context for 8 paths, with every kind of element *)
  let with_context builtin =
    let infos =
      List.init 8 ~f:(fun i ->
        let info =
          match i % 4 with
          | 0 -> "path = true;"
          | 1 -> "allOutputs = true;"
          | 2 -> {|outputs = [ "out" "dev" ];|}
          | _ -> {|path = true; outputs = [ "out" ];|}
        in
        [%string {|"%{store_path_string i}.drv" = { %{info} };|}])
      |> String.concat ~sep:" "
    in
    Nox.Parser.parse_string
      [%string {|builtins.%{builtin} (builtins.appendContext "x" { %{infos} })|}]
  ;;

  let has_context = with_context "hasContext"
  let get_context = with_context "getContext"

  let%bench "hasContext, for comparison" =
    Nox.Value.recursive_force
      Parallel.sequential
      (Nox.eval Parallel.sequential ~env has_context)
  ;;

  let%bench "getContext" =
    Nox.Value.recursive_force
      Parallel.sequential
      (Nox.eval Parallel.sequential ~env get_context)
  ;;
end

module%bench Store_path = struct
  let canonical = store_path_string 0

  let not_canonical =
    "/nix//store/./" ^ String.chop_prefix_exn (store_path_string 0) ~prefix:"/nix/store/"
  ;;

  let%bench "parse a canonical path" = Nox.Store_path.parse canonical
  let%bench "parse a path that isn't canonical" = Nox.Store_path.parse not_canonical
end

module%bench To_string = struct
  let env =
    Nox.Env.create
      ~directory:(File_path.Absolute.of_string "/")
      ~store:(Nox.Store.read_only ())
    |> Nox.Env.with_builtins
  ;;

  let to_string_expr ~with_context =
    let s =
      if with_context
      then
        [%string
          {|builtins.appendContext "x" { "%{store_path_string 0}" = { path = true; }; }|}]
      else {|"x"|}
    in
    Nox.Parser.parse_string
      [%string
        {|let s = %{s}; in builtins.toString (builtins.genList (i: if i - i / 10 * 10 == 0 then [ ] else s) 1000)|}]
  ;;

  let without_context = to_string_expr ~with_context:false
  let with_context = to_string_expr ~with_context:true

  let%bench "toString of a list of 1000 strings without context" =
    Nox.Value.recursive_force
      Parallel.sequential
      (Nox.eval Parallel.sequential ~env without_context)
  ;;

  let%bench "toString of a list of 1000 strings with context" =
    Nox.Value.recursive_force
      Parallel.sequential
      (Nox.eval Parallel.sequential ~env with_context)
  ;;
end
