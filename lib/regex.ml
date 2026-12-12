open! Core
open! Import

type t =
  { find : Re.re
  ; groups : Re.re
  }

let of_string pattern =
  match Re.Posix.re pattern with
  | exception (Re.Posix.Parse_error | Re.Posix.Not_supported) -> Null
  | re ->
    This
      { find = Re.compile (Re.longest re)
      ; groups = Re.compile (Re.first (Re.seq [ Re.start; re; Re.stop ]))
      }
;;

(* Compiled regular expressions by pattern. Compiling is much slower than matching, and
   programs use few distinct patterns, often many times. *)
let cache : (string, t) Portable_lockfree_htbl.t =
  Portable_lockfree_htbl.create ~shrinking_allowed:false (module String)
;;

let of_value_exn par ~loc v =
  let pattern = Value.string_without_context_exn par ~loc v in
  match Portable_lockfree_htbl.find cache pattern with
  | This t -> t
  | Null ->
    (match of_string pattern with
     | This t ->
       ignore (Portable_lockfree_htbl.add cache ~key:pattern ~data:t : t or_null);
       t
     | Null ->
       Diagnostic.raise
         ~loc
         [%string "invalid regular expression %{Diagnostic.quote pattern}"])
;;

let groups_to_value groups : Value.t =
  List
    (Iarray.map groups ~f:(fun (group : string or_null) : Value.t ->
       match group with
       | Null -> Null
       | This s -> String s))
;;

(* The groups of [t] matching the whole of [s] from [start] to [stop] *)
let match_span t s ~start ~stop =
  match Re.exec_opt ~pos:start ~len:(stop - start) t.groups s with
  | None -> Null
  | Some g ->
    (* Group 0 is the whole match *)
    This
      (Iarray.init
         (Re.Group.nb_groups g - 1)
         ~f:(fun i ->
           let i = i + 1 in
           if Re.Group.test g i then This (Re.Group.get g i) else Null))
;;

let match_whole t s = match_span t s ~start:0 ~stop:(String.length s)

let groups t s ~start ~stop =
  match match_span t s ~start ~stop with
  | This groups -> groups
  | Null ->
    raise_s
      [%message
        "Regex: [groups] didn't match a span that [find] matched"
          (s : string)
          (start : int)
          (stop : int)]
;;

let split t s =
  let length = String.length s in
  (* [acc] is the parts so far, in reverse *)
  let rec loop ~search_from ~unmatched_from acc =
    let unmatched ~until : Value.t =
      String (String.sub s ~pos:unmatched_from ~len:(until - unmatched_from))
    in
    let done_ () = Iarray.of_list_rev (unmatched ~until:length :: acc) in
    if search_from > length
    then done_ ()
    else (
      match Re.exec_opt ~pos:search_from t.find s with
      | None -> done_ ()
      | Some m ->
        let start, stop = Re.Group.offset m 0 in
        let acc =
          groups_to_value (groups t s ~start ~stop) :: unmatched ~until:start :: acc
        in
        (* An empty match was the longest one at [start], so there's no non-empty one
           there either, and the next match starts later *)
        loop
          ~search_from:(if stop = start then stop + 1 else stop)
          ~unmatched_from:stop
          acc)
  in
  Value.List (loop ~search_from:0 ~unmatched_from:0 [])
;;
