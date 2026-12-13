@@ portable

open! Core
open! Import

(** [builtins.fromJSON]: the value [json] describes. Integers that fit in 64 bits become
    integers, other numbers become floats, and objects become attrsets in which the last
    of duplicate keys wins. *)
val from_json : loc:Location.t -> string -> Value.t
