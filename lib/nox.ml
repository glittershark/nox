open! Core
open! Await
open! Async
module Ast = Ast
module Location = Location
module Ident = Ident
module Value = Value
module Parser = Parser
module Diagnostic = Diagnostic
module Report = Report

(* Referring to a value in [Import_cache] makes sure it's linked, so that it registers
   [import] with [Builtins]. A module alias isn't enough: it doesn't count as a dependency
   on the module. *)
let (_ : _) = Import_cache.import

module Env = struct
  include Env

  let with_builtins t = Builtins.add_to_env t
end

let eval par ~env expr = Eval.eval par ~env expr

let with_parallel ~f =
  Concurrent_in_async.schedule_with_concurrent Terminator.unkillable ~f:(fun conc ->
    let scheduler =
      Parallel_scheduler.scheduler ~on_root:(Concurrent.scheduler conc) ()
    in
    let conc = Concurrent.create (Concurrent.await conc) ~scheduler in
    f conc [@nontail])
;;

module Eval = struct
  module Input = struct
    type t =
      | Expr of string
      | Path of File_path.t

    let param =
      Command.Param.choose_one_non_optional
        ~if_nothing_chosen:Raise
        [ (let%map_open.Command expr =
             flag "expr" (required string) ~doc:"EXPR expr to evaluate"
           in
           Expr expr)
        ; (let%map_open.Command path =
             flag "file" (required File_path.arg_type) ~doc:"PATH file path to evaluate"
           in
           Path path)
        ]
    ;;

    (* Returns the file that the source was read from, if any, and the source *)
    let load = function
      | Expr expr -> return (Null, expr)
      | Path path ->
        let%bind path =
          if%map Filesystem_async.is_directory_exn path
          then File_path.append_part path (File_path.Part.of_string "default.nix")
          else path
        in
        let%map source = Filesystem_async.read_file path
        and path = Filesystem_async.realpath_relative_to_cwd path in
        This path, source
    ;;

    let directory = function
      | Expr _ -> Filesystem_async.getcwd ()
      | Path path ->
        let%bind path = Filesystem_async.realpath_relative_to_cwd path in
        if%map Filesystem_async.is_directory_exn (File_path.of_absolute path)
        then path
        else File_path.Absolute.dirname_exn path
    ;;
  end

  module Autocall_args = struct
    let param =
      let%map_open.Command value_args =
        flag
          "arg"
          (listed
             (Arg_type.create (fun s ->
                let k, v = String.lsplit2_exn s ~on:'=' in
                let value =
                  match (Parser.parse_string v).desc with
                  | Lit v -> v
                  | _ -> failwith "Parse failed: expected literal value"
                in
                Ident.of_string k, value)))
          ~doc:
            "KEY=VALUE pass an argument as a Nix value to the top-level function that \
             the input evaluates to"
      and string_args =
        flag
          "argstr"
          (listed
             (Arg_type.create (fun s ->
                let k, v = String.lsplit2_exn s ~on:'=' in
                Ident.of_string k, Value.String v)))
          ~doc:
            "KEY=VALUE pass an argument as a string to the top-level function that the \
             input evaluates to"
      in
      Ident.Map.of_alist_exn (value_args @ string_args)
    ;;
  end

  let command =
    Command.async
      ~summary:"Evaluate and print the result of a nix expression"
      (let%map_open.Command () = return ()
       and input = Input.param
       and autocall_args = Autocall_args.param in
       fun () ->
         let%bind file, input = Input.load input
         and directory = Input.directory input in
         let env = Env.create ~directory |> Env.with_builtins in
         (* Errors are returned as [Diagnostic.t]s, which (unlike [exn]) are portable *)
         let to_diagnostic = function
           | Diagnostic.Error diagnostic -> diagnostic
           (* TODO: Exceptions that aren't diagnostics, like internal errors and I/O
              errors, have no location. We could at least say what was being evaluated
              when they were raised. *)
           | exn ->
             Diagnostic.create
               ~loc:Location.none
               ~notes:[ Exn.to_string exn ]
               "evaluation failed with an unexpected exception"
         in
         with_parallel ~f:(fun conc ->
           match Parser.parse_string ?file:(Or_null.to_option file) input with
           | exception exn -> Error (to_diagnostic exn)
           | expr ->
             Concurrent.spawn_join conc () ~f:(fun _ par _ ->
               match
                 eval par ~env expr
                 |> Eval.maybe_autocall par ~loc:expr.loc ~args:autocall_args
                 |> Value.recursive_force par
                 |> Value.to_string par
               with
               | res ->
                 Core.print_endline res;
                 Ok ()
               | exception exn -> Error (to_diagnostic exn)))
         >>= function
         | Ok () -> return ()
         | Error diagnostic ->
           (* Locations outside of any file are in the [-expr] input *)
           let string_source =
             match file with
             | Null -> Some input
             | This _ -> None
           in
           Core.eprintf
             "%s\n%!"
             (Report.to_string
                ?string_source
                ~color:(Stdlib.Out_channel.isatty Stdlib.stderr)
                diagnostic);
           exit 1)
  ;;
end

let command =
  Command.group ~summary:"nOx - an oxcaml nix evaluator" [ "eval", Eval.command ]
;;
