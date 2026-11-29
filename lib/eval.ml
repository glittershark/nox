open! Core
open! Import
module Env = Env

let rec eval par ~(env : Env.t) (expr : Ast.expr) =
  match expr.desc with
  | Lit v -> v
  | Ident ident ->
    (match Env.find par env ~ident with
     | Null -> raise_s [%message "Identifier not bound" (ident : Ident.t)]
     | This v -> v)
  | String_lit { parts } ->
    let s =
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
            |> eval ~env par
            |> Value.coerce_to_string
                 par
                 ~kind:Value.Coercion_kind.for_string_interpolation)
        ~combine:(fun par s1 s2 -> s1 ^ s2)
    in
    String s
  (* short-circuiting binops *)
  | Bin_op { lhs; op = (And | Or) as op; rhs } ->
    let lhs_v = eval par ~env lhs in
    let to_bool v =
      match Value.recursive_force par v with
      | Bool b -> b
      | v -> raise_s [%message "Expected a Boolean but got:" ~_:(v : Value.t)]
    in
    (match to_bool (Value.recursive_force par lhs_v), op with
     | true, And | false, Or -> Bool (eval par ~env rhs |> to_bool)
     | res, (And | Or) -> Bool res
     | _, _ -> assert false)
  | Bin_op { lhs; op; rhs } ->
    let #(lhs_v, rhs_v) =
      Parallel.fork_join2
        par
        (fun par -> eval par ~env lhs)
        (fun par -> eval par ~env rhs)
    in
    (match op with
     | Eq -> Bool (Value.equal par lhs_v rhs_v)
     | Neq -> Bool (not (Value.equal par lhs_v rhs_v))
     | Plus -> Value.plus par lhs_v rhs_v
     | Minus -> Value.minus par lhs_v rhs_v
     | And | Or -> assert false)
  | If { cond; then_; else_ } ->
    let cond = eval par ~env cond in
    (match Value.recursive_force par cond with
     | Bool true -> eval par ~env then_
     | Bool false -> eval par ~env else_
     | _ -> raise_s [%message "Expected boolean in condition of if"])
  | Lam { args; body } -> Lambda { args; body }
  | Apply { func; args } -> eval_apply par ~env func args
  | Let { bindings; body } ->
    let { Value.Attrs.attrs = bindings } = eval_attrset par ~env bindings in
    let env = Env.merge env bindings in
    eval par ~env body
  | List lst ->
    lst
    |> Parallel.Arrays.Iarray.of_iarray
    |> Parallel.Arrays.Iarray.map par ~f:(fun par expr -> eval par ~env expr)
    |> Parallel.Arrays.Iarray.to_iarray
    |> List
  | Attrset attrs -> eval_attrset par ~env attrs |> Attrs
  | Select { source; path; default } ->
    let source = eval par ~env source in
    Iarray.fold_until
      path
      ~init:source
      ~f:(fun res attr ->
        let attr = eval_attr par ~env attr in
        match Value.recursive_force par res with
        | Attrs { attrs } ->
          (match Map.find attrs attr with
           | None ->
             Stop
               (match default with
                | Null -> raise_s [%message "Attr not found" (path : Ast.attr_path)]
                | This default -> eval par ~env default)
           | Some value -> Continue value)
        | _ -> raise_s [%message "Not an attribute set"])
      ~finish:Fn.id [@nontail]
  | With { attrs; body } ->
    let attrs = thunk ~env attrs in
    let env = Env.add_with env ~attrs in
    eval par ~env body

and eval_apply par ~env func args =
  let #(func_v, args_vs) =
    Parallel.fork_join2
      par
      (fun par -> eval par ~env func)
      (fun par ->
        args
        |> Parallel.Arrays.Iarray.of_iarray
        |> Parallel.Arrays.Iarray.map par ~f:(fun par arg -> eval par ~env arg)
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
        env'
        <- Env.set
             env'
             ~ident:(Iarray.unsafe_get arg_names i)
             ~value:(Iarray.unsafe_get args_vs i)
      done;
      env'
    in
    let res = eval par ~env body in
    if nargs_in_apply = nargs_in_lambda
    then res
    else (
      (* over-application *)
      let extra_args =
        Iarray.init (nargs_in_apply - nargs_in_lambda) ~f:(fun i ->
          string_of_int i |> Ident.of_string)
      in
      Lambda
        { args = extra_args
        ; body =
            { desc =
                Apply
                  { func = { desc = Lit res }
                  ; args =
                      Iarray.map extra_args ~f:(fun arg : Ast.expr ->
                        { desc = Ident arg })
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
                           else Ident (Iarray.get extra_args (i - nargs_in_apply)))
                      })
                }
          }
      })

and eval_attrset par ~env bindings =
  { Value.Attrs.attrs =
      (* TODO: parallel fold with recursive merge *)
      Iarray.fold
        bindings
        ~init:(Ident.Map.empty : Value.t Ident.Map.t)
        ~f:(fun res (attrpath, value) ->
          let rec assign m n =
            match n with
            | 0 -> m
            | n ->
              let key =
                Iarray.get attrpath (Iarray.length attrpath - n) |> eval_attr par ~env
              in
              (match n with
               | 1 -> Map.set m ~key ~data:(thunk ~env value)
               | n ->
                 Map.update m key ~f:(fun next ->
                   let next =
                     match Option.map ~f:(Value.recursive_force par) next with
                     | None -> Ident.Map.empty
                     | Some (Value.Attrs { attrs }) -> attrs
                     | _ -> raise_s [%message "Attribute already defined"]
                   in
                   Value.Attrs { attrs = assign next (n - 1) })
                 [@nontail])
          in
          assign res (Iarray.length attrpath) [@nontail])
  }

and eval_attr _par ~env (attr : Ast.attr) =
  match attr with
  | Ident_attr i -> i
  | String_attr s ->
    (* TODO: interpolation *)
    Ident.of_string s

and thunk ~env expr = Value.thunk (fun par -> eval par ~env expr)
