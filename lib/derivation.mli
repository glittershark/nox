@@ portable

open! Core

(** Store derivations: what Nix writes to the store to describe a build, and how the store
    paths of derivations and their outputs are computed *)

(** How a fixed output's hash covers its contents *)
module Method : sig
  type t =
    | Flat (** The hash of a single file's contents *)
    | Nar (** The hash of the output serialised as a NAR *)
  [@@deriving compare, equal, hash, sexp_of]
end

module Output : sig
  type t =
    | Input_addressed of { path : Store_path.t }
    (** A path computed from the derivation, with its outputs left out *)
    | Fixed of
        { path : Store_path.t
        ; method_ : Method.t
        ; hash : Nix_hash.t
        } (** A path computed from the output's hash, which is given in advance *)
    | Deferred (** An input-addressed output whose path isn't known yet *)

  (** The output's path, or [""] if it's [Deferred] *)
  val path : t -> string
end

type t = private
  { name : string (** Not part of the derivation, but output paths are named after it *)
  ; outputs : (string * Output.t) iarray (** Sorted by name *)
  ; input_drvs : (Store_path.t * string iarray) iarray
  (** The outputs of other derivations that this one uses, sorted by derivation path, each
      with sorted outputs *)
  ; input_srcs : Store_path.t iarray (** Store paths that this one uses, sorted *)
  ; platform : string
  ; builder : string
  ; args : string iarray
  ; env : (string * string) iarray
  (** Sorted by name. Each output has a variable, set to its path. *)
  }

(** [input_drvs] are [(drv_path, output)] pairs. [outputs], [input_drvs] and [input_srcs]
    can be in any order, and [input_drvs] and [input_srcs] can have duplicates. [env] must
    be sorted by name, without duplicates. Each output's variable replaces any in [env]. *)
val create
  :  name:string
  -> outputs:(string * Output.t) iarray
  -> input_drvs:(Store_path.t * string) list
  -> input_srcs:Store_path.t list
  -> platform:string
  -> builder:string
  -> args:string iarray
  -> env:(string * string) iarray
  -> t

(** [t] with each output's path filled in from [paths], which has a path for each output,
    in order *)
val with_input_addressed_paths : t -> Store_path.t iarray -> t

(** The derivation in Nix's ATerm format, as it's written to the store *)
val to_aterm : t -> string

(** The SHA-256 of [to_aterm t], without making the string *)
val aterm_hash : t -> Nix_hash.t

(** The store paths that the derivation refers to: its sources and input derivations,
    sorted, without duplicates *)
val references : t -> Store_path.t iarray

(** Nix's [hashDerivationModulo]: a hash for each output, in order, which input-addressed
    output paths are computed from. The hash of a fixed output covers only its path and
    hash. For other outputs it's the hash of the ATerm, but with each input derivation
    replaced by the base 16 hash of the outputs used, which [input_hashes] gives for each
    input derivation, so that changing how a fixed output is fetched doesn't change
    everything that depends on it. [mask_outputs] leaves out the output paths, for
    computing them. Raises a diagnostic at [loc] if an output used has no hash. *)
val hash_modulo
  :  t
  -> loc:Location.t
  -> mask_outputs:bool
  -> input_hashes:(Store_path.t -> (string * string) iarray) @ local
  -> (string * Nix_hash.t) iarray

(** Nix's [outputPathName]: the name of the store path of [output] *)
val output_path_name : drv_name:string -> output:string -> string

(** Nix's [makeOutputPath]: the path of an input-addressed output, from its
    {!hash_modulo}. Raises a diagnostic at [loc] if {!output_path_name} isn't valid in a
    store path. *)
val input_addressed_path
  :  loc:Location.t
  -> drv_name:string
  -> output:string
  -> Nix_hash.t
  -> Store_path.t

(** Nix's [makeFixedOutputPath], for an output named [name] without references. Raises a
    diagnostic at [loc] if [name] isn't valid in a store path. *)
val fixed_output_path
  :  loc:Location.t
  -> name:string
  -> Method.t
  -> Nix_hash.t
  -> Store_path.t
