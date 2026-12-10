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

module Split_part : sig
  type t =
    | Unmatched of string
    | Match of string or_null iarray
    (** A match's groups, [Null] for a group that didn't participate *)
end

(** The parts of [s] between the matches of [t], interleaved with the matches. It starts
    and ends with an [Unmatched] part, which can be empty. *)
val split : t -> string -> Split_part.t list
