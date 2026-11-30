open! Core
open! Import
module Env = Env

module Context = struct
  type t = { directory : File_path.Absolute.t } [@@deriving sexp_of, fields ~getters]

  let create ~directory = { directory }
end

let rec eval par ~context ~(env : Env.t) (expr : Ast.expr) =
  match expr.desc with
  | Lit v -> v
  | Ident ident -> Env.find_exn par env ~ident
  | String_lit { parts } -> String (eval_string_parts par ~context ~env parts)
  (* short-circuiting binops *)
  | Bin_op { lhs; op = (And | Or) as op; rhs } ->
    let lhs_v = eval par ~context ~env lhs in
    let to_bool v =
      match Value.recursive_force par v with
      | Bool b -> b
      | v -> raise_s [%message "Expected a Boolean but got:" ~_:(v : Value.t)]
    in
    (match to_bool (Value.recursive_force par lhs_v), op with
     | true, And | false, Or -> Bool (eval par ~context ~env rhs |> to_bool)
     | res, (And | Or) -> Bool res
     | _, _ -> assert false)
  | Bin_op { lhs; op; rhs } ->
    let #(lhs_v, rhs_v) =
      Parallel.fork_join2
        par
        (fun par -> eval par ~context ~env lhs)
        (fun par -> eval par ~context ~env rhs)
    in
    (match op with
     | Eq -> Bool (Value.equal par lhs_v rhs_v)
     | Neq -> Bool (not (Value.equal par lhs_v rhs_v))
     | Plus -> Value.plus par lhs_v rhs_v
     | Minus -> Value.minus par lhs_v rhs_v
     | And | Or -> assert false)
  | If { cond; then_; else_ } ->
    let cond = eval par ~context ~env cond in
    (match Value.recursive_force par cond with
     | Bool true -> eval par ~context ~env then_
     | Bool false -> eval par ~context ~env else_
     | _ -> raise_s [%message "Expected boolean in condition of if"])
  | Lam { args; body } -> Lambda { args; body }
  | Apply { func; args } -> eval_apply par ~context ~env func args
  | Let { bindings; body } ->
    let { Value.Attrs.attrs = bindings } =
      eval_attrset par ~context ~env ~recursive:true bindings
    in
    let env = Env.merge env bindings in
    eval par ~context ~env body
  | List lst ->
    lst
    |> Parallel.Arrays.Iarray.of_iarray
    |> Parallel.Arrays.Iarray.map par ~f:(fun par expr -> eval par ~context ~env expr)
    |> Parallel.Arrays.Iarray.to_iarray
    |> List
  | Attrset { attrs; recursive } ->
    eval_attrset par ~context ~env ~recursive attrs |> Attrs
  | Select { source; path; default } ->
    let source = eval par ~context ~env source in
    Iarray.fold_until
      path
      ~init:source
      ~f:(fun res attr ->
        let attr = eval_attr par ~env attr in
        let attrs = Value.to_attrs_exn par res in
        match Map.find attrs.attrs attr with
        | None ->
          Stop
            (match default with
             | Null -> raise_s [%message "Attr not found" (path : Ast.attr_path)]
             | This default -> eval par ~context ~env default)
        | Some value -> Continue value)
      ~finish:Fn.id [@nontail]
  | Path_lit { parts } ->
    let raw = eval_string_parts par ~context ~env parts in
    let path = File_path.of_string raw in
    let path =
      File_path.make_absolute ~under:(Context.directory context) path
      (* TODO: non-naive? *)
      |> File_path.Absolute.simplify_dot_and_dot_dot_naively
    in
    Path path
  | With { attrs; body } ->
    let attrs = thunk ~context ~env attrs in
    let env = Env.add_with env ~attrs in
    eval par ~context ~env body

and eval_apply par ~context ~env func args =
  let #(func_v, args_vs) =
    Parallel.fork_join2
      par
      (fun par -> eval par ~context ~env func)
      (fun par ->
        args
        |> Parallel.Arrays.Iarray.of_iarray
        |> Parallel.Arrays.Iarray.map par ~f:(fun par arg -> eval par ~context ~env arg)
        |> Parallel.Arrays.Iarray.to_iarray)
  in
  let { Value.Lambda.args = arg_names; body } =
    match Value.deep_force par func_v with
    | Lambda l -> l
    | _ -> raise_s [%message "Expected function"]
  in
  let nargs_in_lambda = Iarray.length arg_names in
  let nargs_in_apply = Iarray.length args_vs in
  if nargs_in_apply >= nargs_in_lambda
  then (
    let env =
      let mutable env' = env in
      for i = 0 to nargs_in_lambda - 1 do
        let value = Iarray.unsafe_get args_vs i in
        match Iarray.unsafe_get arg_names i with
        | Plain ident -> env' <- Env.set env' ~ident ~value
        | Formals _ -> failwith "TODO"
      done;
      env'
    in
    let res = eval par ~context ~env body in
    if nargs_in_apply = nargs_in_lambda
    then res
    else (
      (* over-application *)
      let extra_args =
        Iarray.init (nargs_in_apply - nargs_in_lambda) ~f:(fun i : Ast.argument ->
          string_of_int i |> Ident.of_string |> Plain)
      in
      Lambda
        { args = extra_args
        ; body =
            { desc =
                Apply
                  { func = { desc = Lit res }
                  ; args =
                      Iarray.map extra_args ~f:(fun arg : Ast.expr ->
                        match arg with
                        | Plain ident -> { desc = Ident ident }
                        | Formals _ -> failwith "TODO")
                  }
            }
        }))
  else (
    (* under-application *)
    let extra_args = Iarray.subo arg_names ~pos:(nargs_in_lambda - nargs_in_apply) in
    Lambda
      { args = extra_args
      ; body =
          { desc =
              Apply
                { func = { desc = Lit func_v }
                ; args =
                    Iarray.init nargs_in_lambda ~f:(fun i : Ast.expr ->
                      { desc =
                          (if i < nargs_in_apply
                           then (* TODO: unsafe *)
                             Lit (Iarray.get args_vs i)
                           else (
                             match Iarray.get extra_args (i - nargs_in_apply) with
                             | Plain ident -> Ident ident
                             | Formals _ -> failwith "TODO"))
                      })
                }
          }
      })

and eval_attrset par ~context ~env ~recursive bindings =
  let res_set_once = Set_once.Atomic.create () in
  let binding_env =
    if recursive
    then
      Portable_lazy.from_fun (fun () ->
        Env.add_with
          env
          ~attrs:(Value.thunk (fun _par -> Attrs (Set_once.Atomic.get_exn res_set_once))))
    else Portable_lazy.from_val env
  in
  let already_defined key =
    raise_s [%message "Attribute already defined" ~_:(key : Ident.t)]
  in
  let res =
    { Value.Attrs.attrs =
        (* TODO: parallel fold with recursive merge *)
        Iarray.fold
          bindings
          ~init:(Ident.Map.empty : Value.t Ident.Map.t)
          ~f:(fun res binding ->
            match binding with
            | Plain (attrpath, expr) ->
              let rec assign m n =
                match n with
                | 0 -> m
                | n ->
                  let key =
                    Iarray.get attrpath (Iarray.length attrpath - n) |> eval_attr par ~env
                  in
                  (match n with
                   | 1 ->
                     Map.set
                       m
                       ~key
                       ~data:(thunk ~context ~env:(Portable_lazy.force binding_env) expr)
                   | n ->
                     Map.update m key ~f:(fun next ->
                       let next =
                         match Option.map ~f:(Value.recursive_force par) next with
                         | None -> Ident.Map.empty
                         | Some (Value.Attrs { attrs }) -> attrs
                         | _ -> already_defined key
                       in
                       Value.Attrs { attrs = assign next (n - 1) })
                     [@nontail])
              in
              assign res (Iarray.length attrpath) [@nontail]
            | Inherit attrs ->
              Iarray.fold attrs ~init:res ~f:(fun res attr ->
                let ident = eval_attr par ~env attr in
                match Map.add res ~key:ident ~data:(Env.find_exn par env ~ident) with
                | `Ok m -> m
                | `Duplicate -> already_defined ident)
              [@nontail]
            | Inherit_from { from; attrs } ->
              let from =
                Value.thunk (fun par ->
                  eval par ~context ~env:(Portable_lazy.force binding_env) from)
              in
              Iarray.fold attrs ~init:res ~f:(fun res attr ->
                let ident = eval_attr par ~env attr in
                let data =
                  Value.thunk (fun par ->
                    let from = Value.to_attrs_exn par from in
                    Map.find_exn from.attrs ident)
                in
                match Map.add res ~key:ident ~data with
                | `Ok m -> m
                | `Duplicate -> already_defined ident)
              [@nontail])
    }
  in
  Set_once.Atomic.set_exn res_set_once res;
  res

and eval_attr _par ~env (attr : Ast.attr) =
  match attr with
  | Ident_attr i -> i
  | String_attr s ->
    (* TODO: interpolation *)
    Ident.of_string s

and eval_string_parts par ~context ~env parts =
  Parallel.Arrays.Iarray.fold
    par
    (Parallel.Arrays.Iarray.of_iarray parts)
    ~init:(fun () -> "")
    ~f:(fun par acc part ->
      acc
      ^
      match part with
      | Lit s -> s
      | Interp expr ->
        expr
        |> eval ~context ~env par
        |> Value.coerce_to_string par ~kind:Value.Coercion_kind.for_string_interpolation)
    ~combine:(fun par s1 s2 -> s1 ^ s2)

and thunk ~context ~env expr = Value.thunk (fun par -> eval par ~context ~env expr)
