open! Core
module Ast = Ast
module Location = Location
module Ident = Ident

module Value = struct
  include Value
  module String_context = String_context
end

module Parser = Parser
module Diagnostic = Diagnostic
module Report = Report
module Nix_hash = Nix_hash
module Store_path = Store_path
module Store = Store
module From_toml = From_toml

(* Referring to a value in [Import_cache] makes sure it's linked, so that it registers
   [import] with [Builtins]. A module alias isn't enough: it doesn't count as a dependency
   on the module. *)
let (_ : _) = Import_cache.import

module Env = struct
  include Env

  let with_builtins t = Builtins.add_to_env t
end

module Config = struct
  let print_traces = Builtins.print_traces
end

let eval par ~env expr = Eval.eval par ~env expr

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
      | Expr expr -> Null, expr
      | Path path ->
        let path =
          if Filesystem_core.is_directory_exn path
          then File_path.append_part path (File_path.Part.of_string "default.nix")
          else path
        in
        let source = Filesystem_core.read_file path in
        This (Filesystem_core.realpath_relative_to_cwd path), source
    ;;

    let directory = function
      | Expr _ -> Filesystem_core.getcwd ()
      | Path path ->
        let path = Filesystem_core.realpath_relative_to_cwd path in
        if Filesystem_core.is_directory_exn (File_path.of_absolute path)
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

  let maybe_select_attrset par attr value =
    let loc = Location.none in
    match attr with
    | None -> value
    | Some attr_path ->
      Iarray.fold attr_path ~init:value ~f:(fun value (attr : Ast.attr) ->
        let attr =
          match attr.name with
          | String_attr parts ->
            Iarray.fold parts ~init:"" ~f:(fun acc part ->
              match part with
              | Interp _ ->
                Diagnostic.raise ~loc "String interpolation not supported here"
              | Lit s -> acc ^ s)
            |> Ident.of_string
          | Ident_attr id -> id
        in
        Value.Attrs.find_exn ~loc (Value.to_attrs_exn par ~loc value) attr)
      [@nontail]
  ;;

  let command =
    Command.basic
      ~summary:"Evaluate and print the result of a nix expression"
      (let%map_open.Command () = return ()
       and input = Input.param
       and attr =
         flag
           "attr"
           ~aliases:[ "-A" ]
           (optional (Arg_type.create Parser.Attr_path.parse_string))
           ~doc:
             "ATTR_PATH Select an attribute from the top-level Nix expression being \
              evaluated. The attribute path ATTR_PATH is a sequence of atribute names \
              separated by dots."
       and autocall_args = Autocall_args.param
       and error_on_function_equality =
         flag
           "error-on-function-equality"
           no_arg
           ~doc:
             "raise an error when two functions are compared for equality. Nix considers \
              a value containing functions equal to itself, but nox doesn't, so this \
              finds comparisons that can differ."
       and max_workers =
         flag
           "max-workers"
           (optional int)
           ~doc:
             "WORKERS Maximum number of parallel workers to spawn. Defaults to the \
              number of cores."
       in
       fun () ->
         Dynamic.set_root Value.error_on_function_equality error_on_function_equality;
         let max_workers =
           Option.value_or_thunk max_workers ~default:Multicore.max_domains
         in
         let directory = Input.directory input in
         let file, input = Input.load input in
         let env =
           Env.create ~directory ~store:(Store.read_only ()) |> Env.with_builtins
         in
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
         let result =
           match Parser.parse_string ?file:(Or_null.to_option file) input with
           | exception exn -> Error (to_diagnostic exn)
           | expr ->
             Parallel_scheduler.with_parallel ~max_workers (fun par ->
               match
                 eval par ~env expr
                 |> Eval.maybe_autocall par ~loc:expr.loc ~args:autocall_args
                 |> maybe_select_attrset par attr
                 |> Value.recursive_force par
                 |> Value.to_string par
               with
               | res ->
                 Core.print_endline res;
                 Ok ()
               | exception exn -> Error (to_diagnostic exn))
         in
         match result with
         | Ok () -> ()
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
           Stdlib.exit 1)
  ;;
end

let command =
  Command.group ~summary:"nOx - an oxcaml nix evaluator" [ "eval", Eval.command ]
;;
