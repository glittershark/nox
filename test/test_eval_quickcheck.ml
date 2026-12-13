open! Core
open! Ox
open Expect_test_helpers_core

let env =
  Nox.Env.create
    ~directory:(File_path.Absolute.of_string "/eval/directory")
    ~store:(Nox.Store.read_only ())
;;

let eval expr =
  Nox.eval ~env Parallel.sequential expr
  |> Nox.Value.deep_force Parallel.sequential ~loc:Nox.Location.none
;;

let check_evaluates_to expr ~expect =
  match eval expr with
  | Integer actual -> [%test_result: int] (I64.to_int_exn actual) ~expect
  | other -> raise_s [%message "expected an integer" (other : Nox.Value.t)]
;;

(* Closed arithmetic. The type has no scoping rules, so the generator and shrinker can
   both be derived. *)
module Arith = struct
  type t =
    (* Small enough that sums can't overflow, in nix's 64-bit integers or OCaml's 63-bit
       ones, so that they agree *)
    | Int of
        (int
        [@quickcheck.generator
          Base_quickcheck.Generator.int_inclusive (-1_000_000_000_000) 1_000_000_000_000])
    | Add of t * t
    | Sub of t * t
  [@@deriving sexp_of, quickcheck]

  let rec to_expr (t : t) : Nox.Ast.expr =
    let loc = Nox.Location.none in
    match t with
    | Int i -> { desc = Lit (Integer (I64.of_int i)); loc }
    | Add (lhs, rhs) ->
      { desc = Bin_op { lhs = to_expr lhs; op = Plus; rhs = to_expr rhs }; loc }
    | Sub (lhs, rhs) ->
      { desc = Bin_op { lhs = to_expr lhs; op = Minus; rhs = to_expr rhs }; loc }
  ;;

  let rec eval = function
    | Int i -> i
    | Add (lhs, rhs) -> eval lhs + eval rhs
    | Sub (lhs, rhs) -> eval lhs - eval rhs
  ;;
end

let%expect_test "arithmetic agrees with OCaml" =
  quickcheck_m (module Arith) ~f:(fun t ->
    check_evaluates_to (Arith.to_expr t) ~expect:(Arith.eval t))
;;

(* Arithmetic plus [let]. A [Var] is only legal where a binding encloses it, so the
   generator is written by hand to thread the set of names in scope. *)
module Term = struct
  type t =
    | Int of int
    | Var of string
    | Add of t * t
    | Sub of t * t
    | Let of string * t * t
  [@@deriving sexp_of]

  let rec to_expr (t : t) : Nox.Ast.expr =
    let loc = Nox.Location.none in
    match t with
    | Int i -> { desc = Lit (Integer (I64.of_int i)); loc }
    | Var name -> { desc = Ident (Nox.Ident.of_string name); loc }
    | Add (lhs, rhs) ->
      { desc = Bin_op { lhs = to_expr lhs; op = Plus; rhs = to_expr rhs }; loc }
    | Sub (lhs, rhs) ->
      { desc = Bin_op { lhs = to_expr lhs; op = Minus; rhs = to_expr rhs }; loc }
    | Let (name, bound, body) ->
      { desc =
          Let
            { bindings =
                [: Plain
                     ( [: { name = Ident_attr (Nox.Ident.of_string name); loc } :]
                     , to_expr bound )
                :]
            ; body = to_expr body
            }
      ; loc
      }
  ;;

  let eval t =
    let rec eval env = function
      | Int i -> i
      | Var name -> Map.find_exn env name
      | Add (lhs, rhs) -> eval env lhs + eval env rhs
      | Sub (lhs, rhs) -> eval env lhs - eval env rhs
      | Let (name, bound, body) ->
        (* [let] is recursive, but the generator never refers to [name] within [bound], so
           evaluating [bound] in the enclosing scope is equivalent. *)
        eval (Map.set env ~key:name ~data:(eval env bound)) body
    in
    eval String.Map.empty t
  ;;

  let quickcheck_generator =
    let open Base_quickcheck.Generator in
    let open Let_syntax in
    (* A small pool of names, so bindings shadow each other often enough to exercise it. *)
    let names = [ "a"; "b"; "c" ] in
    let rec gen ~in_scope ~depth =
      let leaves =
        let int_leaf =
          let%map i = int_inclusive (-1000) 1000 in
          Int i
        in
        match in_scope with
        | [] -> [ int_leaf ]
        | _ :: _ ->
          [ int_leaf
          ; (let%map name = of_list in_scope in
             Var name)
          ]
      in
      if depth <= 0
      then union leaves
      else (
        let sub = gen ~in_scope ~depth:(depth - 1) in
        union
          (leaves
           @ [ (let%map lhs = sub
                and rhs = sub in
                Add (lhs, rhs))
             ; (let%map lhs = sub
                and rhs = sub in
                Sub (lhs, rhs))
             ; (let%bind name = of_list names in
                (* [let] is recursive, so [name] in [bound] would refer to the binding
                   itself (infinite recursion), not to any outer binding it shadows. *)
                let%map bound =
                  gen
                    ~in_scope:(List.filter in_scope ~f:(Fn.non (String.equal name)))
                    ~depth:(depth - 1)
                and body = gen ~in_scope:(name :: in_scope) ~depth:(depth - 1) in
                Let (name, bound, body))
             ]))
    in
    gen ~in_scope:[] ~depth:3
  ;;

  (* Shrinking would have to preserve scoping, which the generic shrinkers can't do. *)
  let quickcheck_shrinker = Base_quickcheck.Shrinker.atomic
end

let%expect_test "let-bound arithmetic agrees with OCaml" =
  Base_quickcheck.Test.run_exn (module Term) ~f:(fun t ->
    check_evaluates_to (Term.to_expr t) ~expect:(Term.eval t))
;;
