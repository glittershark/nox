@@ portable

open! Core
open! Import

val import : Parallel.t @ local -> store:Store.t -> File_path.Absolute.t -> Value.t
