open! Core
module Grace_diagnostic = Grace.Diagnostic

let string_source_name = "«string»"

(* Finds the source code that locations refer to, reading each file at most once *)
module Sources = struct
  (* The source code as we show it. Grace doesn't show the last character of a source that
     doesn't end with a newline (unless it's in a label), so we make sure there is one,
     and control characters (like NUL, which nix rejects in strings) are replaced so that
     they don't mess up the terminal. Neither changes the byte offsets of anything. *)
  let source ~name content : Grace.Source.t =
    let content =
      String.map content ~f:(fun c ->
        if Char.is_print c
           || Char.equal c '\n'
           || Char.equal c '\t'
           || Char.to_int c >= 128
        then c
        else '?')
    in
    let content =
      if String.is_suffix content ~suffix:"\n" then content else content ^ "\n"
    in
    `String { name = Some name; content }
  ;;

  type t =
    { string_source : Grace.Source.t option
    ; display_path : File_path.Absolute.t -> string
    ; files : (File_path.Absolute.t, Grace.Source.t option) Hashtbl.t
    }

  let create ?string_source ?(display_path = File_path.Absolute.to_string) () =
    { string_source = Option.map string_source ~f:(source ~name:string_source_name)
    ; display_path
    ; files = Hashtbl.create (module File_path.Absolute)
    }
  ;;

  let find t (loc : Location.t) =
    match Location.file loc with
    | Null -> t.string_source
    | This path ->
      Hashtbl.find_or_add t.files path ~default:(fun () ->
        (match Corepkgs.contents path with
         | This contents -> Some contents
         | Null ->
           Option.try_with (fun () ->
             In_channel.read_all (File_path.Absolute.to_string path)))
        |> Option.map ~f:(source ~name:(t.display_path path)))
  ;;

  let range t (loc : Location.t) =
    if Location.is_none loc
    then None
    else (
      match find t loc with
      | Some (`String { Grace.Source.content; name = _ } as source) ->
        (* Clamp to the source, in case it has changed since it was parsed *)
        let length = String.length content in
        let #(start, stop) = Location.start_and_end loc in
        let start = Int.min start length in
        let stop = Int.clamp_exn stop ~min:start ~max:length in
        Some
          (Grace.Range.create
             ~source
             (Grace.Byte_index.of_int start)
             (Grace.Byte_index.of_int stop))
      | Some (`File _ | `Reader _) | None -> None)
  ;;

  (* Where [loc] is, for when we can't show it with a snippet of code *)
  let describe t (loc : Location.t) =
    let line, column = Location.start_line_and_column loc in
    let file =
      match Location.file loc with
      | Null -> string_source_name
      | This path -> t.display_path path
    in
    [%string "%{file}:%{line#Int}:%{column#Int}"]
  ;;
end

let message = Grace_diagnostic.Message.create

let to_grace ?string_source ?display_path (diagnostic : Diagnostic.t) =
  let sources = Sources.create ?string_source ?display_path () in
  (* Labels that we can't show with a snippet of code become notes *)
  let label ~priority (loc : Location.t) msg =
    if Location.is_none loc
    then Second None
    else (
      match Sources.range sources loc with
      | Some range -> First (Grace_diagnostic.Label.create ~range ~priority (message msg))
      | None ->
        let msg = if String.is_empty msg then "" else ": " ^ msg in
        Second (Some (message [%string "at %{Sources.describe sources loc}%{msg}"])))
  in
  let labels, unshown =
    label ~priority:Primary diagnostic.loc ""
    :: List.map diagnostic.labels ~f:(fun { loc; message } ->
      label ~priority:Secondary loc message)
    |> List.partition_map ~f:Fn.id
  in
  Grace_diagnostic.create
    ~labels
    ~notes:(List.filter_opt unshown @ List.map diagnostic.notes ~f:message)
    Error
    (message diagnostic.message)
;;

let config ~color = { Grace_ansi_renderer.Config.default with use_ansi = Some color }

let to_string ?string_source ?display_path ?(color = false) diagnostic =
  Format.asprintf
    "%a"
    (Grace_ansi_renderer.pp_diagnostic
       ~config:(config ~color)
       ~code_to_string:Unit.to_string)
    (to_grace ?string_source ?display_path diagnostic)
;;

let to_string_compact ?string_source ?display_path diagnostic =
  Format.asprintf
    "%a"
    (Grace_ansi_renderer.pp_compact_diagnostic
       ~config:(config ~color:false)
       ~code_to_string:Unit.to_string)
    (to_grace ?string_source ?display_path diagnostic)
;;
