@@ portable

open! Core
open! Import

(** Nix regular expressions.

    The syntax is POSIX extended regular expressions. A match is the longest one starting
    at the leftmost position, but its groups come from the first way of matching that
    length in backtracking order, not from the POSIX subexpression rules, because that's
    what libstdc++'s [std::regex] does with [std::regex::extended]. So [(a|ab)(b+)]
    matches ["abb"] with groups ["a"] and ["bb"], where POSIX would have ["ab"] and ["b"]. *)

type t : immutable_data

(** [Null] if [pattern] isn't a valid regular expression *)
val of_string : string -> t or_null

(** Force [v], which should be a string containing a valid regular expression. Errors are
    raised at [loc]. *)
val of_value_exn : Parallel.t @ local -> loc:Location.t -> Value.t -> t

(** A match's groups as a Nix list, with [null] for a group that didn't participate *)
val groups_to_value : string or_null iarray -> Value.t

module Split_part : sig
  type t =
    | Unmatched of string
    | Match of string or_null iarray
    (** A match's groups, [Null] for a group that didn't participate *)
end

(** If [t] matches the whole of [s], the match's groups, [Null] for a group that didn't
    participate *)
val match_whole : t -> string -> string or_null iarray or_null

(** The parts of [s] between the matches of [t], interleaved with the matches. It starts
    and ends with an [Unmatched] part, which can be empty. *)
val split : t -> string -> Split_part.t list
