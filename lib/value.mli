@@ portable

open! Core
open! Ox
open! Import

module Lambda : sig
  type t = Types.lambda =
    { args : Ast.argument iarray
    ; body : Ast.expr
    ; env : Types.env
    ; loc : Location.t (** Where the function is defined: its parameters, for errors *)
    }
  [@@deriving sexp_of]
end

module Attrs : sig
  type t = Types.attrs =
    #{ attrs : Types.value Ident.Map.t
     ; origin : Origin.t (** Where the attributes are defined *)
     }
  [@@deriving sexp_of]

  (** An attrset whose attributes have no locations *)
  val of_alist_exn : (Ident.t * Types.value) list -> t

  (** The value of the attribute [ident], raising an error at [loc] if there isn't one *)
  val find_exn : ?notes:string list -> t -> loc:Location.t -> Ident.t -> Types.value

  (** Nix's [//]: the attributes of both, using the second's if a name is in both *)
  val update : t -> t -> t

  (** Where the attribute [ident] is defined, or [Null] if there isn't one or its location
      isn't known *)
  val location : t -> Ident.t -> Location.t or_null
end

type t = Types.value =
  | Null
  | True
  | False
  | Integer of i64
  | Float of float
  | String of string
  | String_with_context of
      { s : string
      ; context : String_context.t
      }
  | Path of File_path.Absolute.t
  | Attrs of Attrs.t
  | List of t iarray
  | Lambda of Lambda.t
  | Builtin of Types.builtin
  | Thunk of { mutable state : t Thunk.repr [@atomic] }
[@@deriving sexp_of, quickcheck ~generator ~shrinker]

val thunk : (Parallel.t @ local -> t) @ once portable -> t

(** [{ }] *)
val empty_attrs : t

(** [True] or [False] *)
val of_bool : bool -> t

(** An [Integer]. Small ones, which list indices and lengths often are, share a
    preallocated box. *)
val of_int : int -> t

val of_i64 : i64 -> t

(** Construct a string with context *)
val create_string_with_context : string -> String_context.t or_null -> t

(** The context of a WHNF value. Returns [Null] unless [t] is a [String_with_context] *)
val context : t -> String_context.t or_null

(** The string content of a WHNF value, ignoring its context, or [Null] if it isn't a
    string. *)
val string_or_null : t -> string or_null

(** A WHNF value as a [bool], or [Null] if it isn't a Boolean *)
val to_bool : t -> bool or_null

(** Whether a value that's been forced is a string, with or without context *)
val is_string : t -> bool

module (Round_trippable @@ nonportable) : sig @@ portable
  type nonrec t = t [@@deriving sexp_of]

  [%%rederive.nonportable: type nonrec t = t [@@deriving quickcheck ~generator ~shrinker]]
end

(** {2 Operators}

    Errors, like type errors and overflow, are raised as [Diagnostic.Error] at [loc], the
    location of the operator's expression. *)

val plus : Parallel.t @ local -> loc:Location.t -> t -> t -> t

(** [plus] for numbers only (the semantics of [builtins.add]). *)
val add : Parallel.t @ local -> loc:Location.t -> t -> t -> t

val minus : Parallel.t @ local -> loc:Location.t -> t -> t -> t
val div : Parallel.t @ local -> loc:Location.t -> t -> t -> t
val mul : Parallel.t @ local -> loc:Location.t -> t -> t -> t

(** Unary minus. [-x] is [0 - x]. *)
val negate : Parallel.t @ local -> loc:Location.t -> t -> t

(** Compares numbers, strings, and paths, and lists lexicographically, returning a
    negative number, zero, or a positive number. Values that are neither less than nor
    greater than each other, such as NaN and any number, compare as equal. Raises for
    values that can't be compared. *)
val compare : Parallel.t @ local -> loc:Location.t -> t -> t -> int

(** Nix's [<]: [compare v1 v2 < 0] *)
val less_than : Parallel.t @ local -> loc:Location.t -> t -> t -> bool

(** Force one layer of thunks *)
val force : Parallel.t @ local -> t -> t

(** Force as many layers of thunks as necessary until a normal-form value is reached *)
val recursive_force : Parallel.t @ local -> t -> t

(** Whether the value is [null], once forced *)
val is_null : Parallel.t @ local -> t -> bool

(** Force every thunk reachable from a value through lists and attrsets, as
    [builtins.deepSeq] does, and return the value, with its outermost thunks forced. This
    terminates on cyclic values, such as derivations. Values nested more than 10,000 deep
    raise an error at [loc], rather than overflowing the stack. *)
val deep_force : Parallel.t @ local -> loc:Location.t -> t -> t

(** The value as Nix source, forcing everything in it. An attrset or list that has already
    been printed, which is physically equal to one printed before, is printed as
    [«repeated»], so this terminates on cyclic values such as derivations. *)
val to_string : Parallel.t @ local -> t -> string

(** Like [to_string], but without forcing anything: unevaluated thunks print as [«thunk»].
    For error messages, which shouldn't raise or fail to terminate. *)
val describe : t -> string

(** Nix's name for the type of a value, with an article, like ["an integer"] or ["a set"],
    for error messages *)
val type_name : t -> string

(** Returns whether the argument value can be called (it is either a lambda, a builtin, or
    a set with a [__functor] attribute). *)
val is_callable : t -> bool

(** A note for an error message about [t], saying what it is, like ["value: { a = 1; }"].
    Error messages themselves are short, without the value. *)
val describe_for_note : t -> string

(** Raise an error saying that [t] isn't what was [expected], like ["a list"] *)
val type_error
  :  ?labels:Diagnostic.Label.t list
  -> loc:Location.t
  -> expected:string
  -> t
  -> 'a

(** The string content of a value, ignoring its context. Raises if [t] isn't a string. *)
val string_exn : Parallel.t @ local -> loc:Location.t -> t -> string

(** Like [string_exn], but also raises if the string has context, for strings that can't
    refer to store paths, like attribute names *)
val string_without_context_exn : Parallel.t @ local -> loc:Location.t -> t -> string

(** Raise if [context] isn't [Null], for a string [s] that can't refer to store paths *)
val check_no_context : loc:Location.t -> string -> String_context.t or_null -> unit

(** Whether comparing two different functions for equality is an error, rather than
    [false]. Which functions count as the same (see [equal]) isn't always the same as in
    Nix, so this finds comparisons whose results could differ. *)
val error_on_function_equality : bool Dynamic.t

(** Whether [a] and [b] are equal, as for [a == b]. Elements of lists and attrsets are
    equal if they're the same object, even if they contain functions, which are otherwise
    never equal, but [a] and [b] themselves aren't compared that way: [[ f ] == [ f ]] is
    [true], but [f == f] is [false].

    Errors, like comparing functions when [error_on_function_equality] is set, are raised
    at [loc]. *)
val equal : Parallel.t @ local -> loc:Location.t -> t -> t -> bool

(** Like [equal], but [a] and [b] are also equal if they're the same object, as for the
    arguments of [builtins.elem] *)
val equal_or_same : Parallel.t @ local -> loc:Location.t -> t -> t -> bool

module Coercion_kind : sig
  type t =
    { strong : bool
    (** If false only coerce already "stringly" types like strings and paths, but also
        coerce sets that have a [__toString] attribute. Equivalent to passing [false] as
        the [coerceMore] argument of [EvalState::coerceToString] in C++ Nix.

        If true coerce all value types included by a weak coercion, but also coerce
        [null], booleans, integers, floats and lists of coercible types. Consequently, we
        call this a strong coercion. Equivalent to passing [true] as [coerceMore] in C++
        Nix. *)
    ; import_paths : bool
    (** If [import_paths] is [true], paths are imported into the store and their store
        path is the result of the coercion (equivalent to the [copyToStore] argument of
        [EvalState::coerceToString] in C++ Nix). *)
    }
  [@@deriving sexp_of]

  val for_string_interpolation : t

  (** Like [for_string_interpolation], but paths aren't imported into the store, as for
      [builtins.baseNameOf] *)
  val without_importing_paths : t

  (** The coercion done by [builtins.toString] *)
  val for_to_string : t
end

(** {2 Type assertions}

    These raise [Diagnostic.Error] at [loc] if the value has the wrong type. *)

val to_bool_exn : Parallel.t @ local -> loc:Location.t -> t -> bool
val to_int_exn : Parallel.t @ local -> loc:Location.t -> t -> int
val to_list_exn : Parallel.t @ local -> loc:Location.t -> t -> t iarray
val to_attrs_exn : Parallel.t @ local -> loc:Location.t -> t -> Attrs.t

(** Like [to_attrs_exn], but returns the forced value, since [Parallel]'s functions can't
    return an unboxed [Attrs.t] *)
val force_attrs_exn : Parallel.t @ local -> loc:Location.t -> t -> t

val to_path_exn : Parallel.t @ local -> loc:Location.t -> t -> File_path.Absolute.t

(** Check that the value [is_callable], after forcing it *)
val check_function_exn : Parallel.t @ local -> loc:Location.t -> t -> unit

val check_string_exn : Parallel.t @ local -> loc:Location.t -> t -> unit
