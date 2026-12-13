@@ portable

open! Core
open! Import

(** [builtins.derivationStrict]: add the derivation described by an attrset to the store,
    and return an attrset of its [drvPath] and the path of each output *)
val derivation_strict
  :  Parallel.t @ local
  -> env:Env.t
  -> loc:Location.t
  -> Value.t
  -> Value.t

(** [builtins.derivation]: the lazy wrapper around {!derivation_strict} that Nix defines
    in [derivation.nix]. It returns the attrset passed to it, plus an attribute for each
    output, each of which is the same attrset with that output's [outPath], [drvPath],
    [outputName] and [type = "derivation"], and [all] and [drvAttrs]. The derivation is
    only added when an [outPath] or [drvPath] is used. *)
val derivation : Parallel.t @ local -> env:Env.t -> loc:Location.t -> Value.t -> Value.t
