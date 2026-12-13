open! Core
open! Ox
open! Import
module Env = Env

module Context = struct
  type t = { directory : File_path.Absolute.t } [@@deriving sexp_of, fields ~getters]

  let create ~directory = { directory }
end

(* Apply [func_v], which takes [arity] arguments, to the elements of [args_vs] from index
   [first_arg] onwards, of which there are fewer than [arity]. The result is a lambda
   which takes the missing arguments as plain parameters, and passes them on to [func_v]
   along with the ones we already have. The parameter names contain a space, so they can't
   clash with identifiers written in nix source.

   [loc] is the location of the partial application, which is where errors from the
   eventual full application are reported.

   TODO: Errors from the full application should point at the call that completes it,
   rather than at the partial application, which is all we know about here. *)
let partially_apply ~env ~loc func_v ~arity args_vs ~first_arg : Value.t =
  let nargs_in_apply = Iarray.length args_vs - first_arg in
  let nextra = arity - nargs_in_apply in
  let extra_args =
    Iarray.init nextra ~f:(fun i ->
      (* TODO: pre-define? *)
      Ident.of_string [%string "arg %{i#Int}"])
  in
  Lambda
    { args = Iarray.map extra_args ~f:(fun ident : Ast.argument -> Plain ident)
    ; body =
        { desc =
            Apply
              { func = { desc = Lit func_v; loc }
              ; args =
                  Iarray.init arity ~f:(fun i : Ast.expr ->
                    { desc =
                        (if i < nargs_in_apply
                         then (* TODO: unsafe *)
                           Lit (Iarray.get args_vs (first_arg + i))
                         else (
                           (* Each parameter has a frame, and the last is innermost *)
                           let extra = i - nargs_in_apply in
                           Var
                             { ident = Iarray.get extra_args extra
                             ; depth = nextra - 1 - extra
                             ; index = 0
                             }))
                    ; loc
                    })
              }
        ; loc
        }
    ; env
    ; loc
    }
;;

(* A label for errors about the arguments of the function at [lambda_loc], which are
   reported at the call site [loc]. Unless the call site is the function itself, as when
   autocalling a file's function. *)
let defined_here ~(loc : Location.t) ~(lambda_loc : Location.t) : Diagnostic.Label.t list =
  if lambda_loc.start.pos_cnum = loc.start.pos_cnum
  then []
  else [ { loc = lambda_loc; message = "the function is defined here" } ]
;;

let unresolved ident =
  raise_s [%message "Eval: unresolved identifier; see [Resolve]" (ident : Ident.t)]
;;

let unresolved_inherit (attrs : Ast.attr iarray) =
  raise_s [%message "Eval: unresolved inherit; see [Resolve]" (attrs : Ast.attr iarray)]
;;

(* The values of [m], in key order *)
let map_data m =
  let values = Array.create ~len:(Map.length m) Value.Null in
  let (_ : int) =
    Map.fold m ~init:0 ~f:(fun ~key:_ ~data i ->
      values.(i) <- data;
      i + 1)
  in
  Iarray.unsafe_of_array__promise_no_mutation values
;;

let is_interp : Ast.string_part -> bool = function
  | Interp _ -> true
  | Lit _ -> false
;;

(* The first interpolated expression in [parts] from [i] *)
let rec first_interp parts i : Ast.expr or_null =
  if i = Iarray.length parts
  then Null
  else (
    match (Iarray.unsafe_get parts i : Ast.string_part) with
    | Interp expr -> This expr
    | Lit _ -> first_interp parts (i + 1))
;;

(* [parts] concatenated, where [value_at i] is the string value of the interpolation at
   [i]. The parts are copied into the result once. *)
let concat_parts parts ~(value_at : (int -> Value.t) @ local) =
  let part_string i : string =
    match Iarray.unsafe_get parts i with
    | Ast.Lit s -> s
    | Interp _ ->
      (match Value.string_or_null (value_at i) with
       | This s -> s
       | Null -> assert false)
  in
  let n = Iarray.length parts in
  if n = 1
  then part_string 0 [@nontail]
  else (
    let mutable length = 0 in
    for i = 0 to n - 1 do
      length <- length + String.length (part_string i)
    done;
    let buf = Bytes.create length in
    let mutable pos = 0 in
    for i = 0 to n - 1 do
      let s = part_string i in
      Bytes.From_string.blit
        ~src:s
        ~src_pos:0
        ~dst:buf
        ~dst_pos:pos
        ~len:(String.length s);
      pos <- pos + String.length s
    done;
    Bytes.unsafe_to_string ~no_mutation_while_string_reachable:buf)
;;

let rec eval par ~(env : Env.t) (expr : Ast.expr) =
  match expr.desc with
  | Lit v -> v
  | Ident ident -> unresolved ident
  | Var { depth; index; ident = _ } -> Env.lookup env ~depth ~index
  | With_var { ident; withs } -> Env.find_with par env ~loc:expr.loc ~ident ~withs
  | String_lit { parts } ->
    let #(s, context) = eval_string_parts par ~env parts in
    Value.create_string_with_context s context
  (* short-circuiting binops *)
  | Bin_op { lhs; op = (And | Or | Imply) as op; rhs } ->
    let lhs_v = eval par ~env lhs in
    (match Value.to_bool_exn par ~loc:lhs.loc lhs_v, op with
     | true, And | false, Or | true, Imply ->
       Value.of_bool (eval par ~env rhs |> Value.to_bool_exn par ~loc:rhs.loc)
     | res, (And | Or) -> Value.of_bool res
     | false, Imply -> True
     | _, _ -> assert false)
  | Bin_op { lhs; op; rhs } ->
    (* Only fork when both operands need real work *)
    let #(lhs_v, rhs_v) =
      match eval_cheap par ~env lhs with
      | This lhs_v -> #(lhs_v, eval par ~env rhs)
      | Null ->
        (match eval_cheap par ~env rhs with
         | This rhs_v -> #(eval par ~env lhs, rhs_v)
         | Null ->
           Parallel.fork_join2
             par
             (fun par -> eval par ~env lhs)
             (fun par -> eval par ~env rhs))
    in
    let loc = expr.loc in
    (match op with
     | Eq -> Value.of_bool (Value.equal par ~loc lhs_v rhs_v)
     | Neq -> Value.of_bool (not (Value.equal par ~loc lhs_v rhs_v))
     | Plus -> plus par ~env ~loc lhs_v rhs_v
     | Minus -> Value.minus par ~loc lhs_v rhs_v
     | And | Or | Imply -> assert false
     | Div -> Value.div par ~loc lhs_v rhs_v
     | Mul -> Value.mul par ~loc lhs_v rhs_v
     (* Defined in terms of [<], which matters for NaN *)
     | Less -> Value.of_bool (Value.less_than par ~loc lhs_v rhs_v)
     | Greater -> Value.of_bool (Value.less_than par ~loc rhs_v lhs_v)
     | Less_equal -> Value.of_bool (not (Value.less_than par ~loc rhs_v lhs_v))
     | Greater_equal -> Value.of_bool (not (Value.less_than par ~loc lhs_v rhs_v))
     | Update ->
       let #(lhs, rhs) =
         Parallel.fork_join2
           par
           (fun par -> Value.to_attrs_exn par ~loc:lhs.loc lhs_v)
           (fun par -> Value.to_attrs_exn par ~loc:rhs.loc rhs_v)
       in
       Attrs
         { attrs =
             Map.merge_by_case
               ~first:Keep
               ~second:Keep
               ~both:Keep_second
               lhs.attrs
               rhs.attrs
         }
     | Concat ->
       let #(lhs, rhs) =
         Parallel.fork_join2
           par
           (fun par -> Value.to_list_exn par ~loc:lhs.loc lhs_v)
           (fun par -> Value.to_list_exn par ~loc:rhs.loc rhs_v)
       in
       List (Iarray.append lhs rhs))
  | Has_attr { scrutinee; attr_path } ->
    let #(scrutinee, attr_path) =
      Parallel.fork_join2
        par
        (fun par -> eval par ~env scrutinee)
        (fun par ->
          attr_path
          |> Parallel.Arrays.Iarray.of_iarray
          |> Parallel.Arrays.Iarray.map par ~f:(fun par attr -> eval_attr par ~env attr)
          |> Parallel.Arrays.Iarray.to_iarray)
    in
    (match Value.recursive_force par scrutinee with
     | Attrs { attrs } ->
       let rec has attrs i =
         if i >= Iarray.length attr_path
         then false
         else (
           let attr = Iarray.unsafe_get attr_path i in
           match Map.find_or_null attrs attr with
           | Null -> false
           | This _ when i = Iarray.length attr_path - 1 -> true
           | This v ->
             (match Value.recursive_force par v with
              | Attrs { attrs } -> has attrs (i + 1)
              (* Not an attrset, but more attrs in the path *)
              | _ -> false))
       in
       Value.of_bool (has attrs 0)
     | _ -> False)
  | Not operand ->
    operand
    |> eval par ~env
    |> Value.to_bool_exn par ~loc:operand.loc
    |> not
    |> Value.of_bool
  | Negate operand -> operand |> eval par ~env |> Value.negate par ~loc:expr.loc
  | If { cond; then_; else_ } ->
    if eval par ~env cond |> Value.to_bool_exn par ~loc:cond.loc
    then eval par ~env then_
    else eval par ~env else_
  | Lam { args; body; args_loc } -> Lambda { args; body; env; loc = args_loc }
  | Apply { func; args } -> eval_apply par ~env ~loc:expr.loc func args
  | Let { bindings; body } ->
    let #(_, env) = eval_attrset par ~env ~loc:expr.loc ~recursive:true bindings in
    eval par ~env body
  | List lst ->
    (* Elements are lazy. *)
    List (Iarray.map lst ~f:(fun expr -> delay par ~env expr))
  | Attrset { attrs; recursive } ->
    let #(attrs, _) = eval_attrset par ~env ~loc:expr.loc ~recursive attrs in
    Attrs attrs
  | Select { source = source_expr; path; default } ->
    let source = eval par ~env source_expr in
    Iarray.fold_until
      path
      (* The value selected so far, and the location of the expression for it, like [a.b]
         in [a.b.c] *)
      ~init:(source, source_expr.loc)
      ~f:(fun (res, res_loc) (attr : Ast.attr) ->
        let name = eval_attr par ~env attr in
        let continue value =
          Continue_or_stop.Continue (value, Location.span res_loc attr.loc)
        in
        match default with
        | Null ->
          continue
            (Value.Attrs.find_exn
               (Value.to_attrs_exn par ~loc:res_loc res)
               ~loc:attr.loc
               name)
        | This default ->
          (* The default is used if any step isn't an attrset, as well as if it doesn't
             have the attribute *)
          (match Value.recursive_force par res with
           | Attrs attrs ->
             (match Map.find_or_null attrs.attrs name with
              | This value -> continue value
              | Null -> Stop (eval par ~env default))
           | _ -> Stop (eval par ~env default)))
      ~finish:fst [@nontail]
  | Path_lit { parts } ->
    let #(raw, context) = eval_string_parts par ~env parts in
    (match context with
     | Null -> ()
     | This _ ->
       Diagnostic.raise
         ~loc:expr.loc
         "a string that refers to a store path cannot be appended to a path");
    let path = File_path.of_string raw in
    let path =
      File_path.make_absolute ~under:(Env.directory env) path
      (* TODO: non-naive? *)
      |> File_path.Absolute.simplify_dot_and_dot_dot_naively
    in
    Path path
  | With { attrs; body } ->
    let attrs = delay par ~env attrs in
    eval par ~env:(Env.bind1 env attrs) body
  | Assert { cond; body } ->
    if cond |> eval par ~env |> Value.to_bool_exn par ~loc:cond.loc
    then eval par ~env body
    else Diagnostic.raise ~catchable:true ~loc:cond.loc "assertion failed"

and eval_apply par ~env ~loc func args =
  (* Arguments are lazy, so we can't evaluate them in parallel with [func] without risking
     errors or nontermination that nix wouldn't have. Instead, builtins force their strict
     arguments in parallel (see [Builtins.strict2]), as do operators such as [+] in
     function bodies. *)
  let func_v = eval par ~env func in
  if Iarray.length args = 1
  then apply1 par ~env ~loc func_v (delay par ~env (Iarray.unsafe_get args 0))
  else (
    let args_vs = Iarray.map args ~f:(fun arg -> delay par ~env arg) in
    apply par ~env ~loc func_v args_vs ~first_arg:0)

(* Like [apply] with a single argument, but without allocating an array for it in the
   common cases *)
and apply1 par ~env ~loc func_v arg =
  match Value.recursive_force par func_v with
  | Lambda { args = [: Plain _ :]; body; env = lambda_env; loc = _ } ->
    eval par ~env:(Env.bind1 lambda_env arg) body
  | Builtin (Builtin1 { name = _; impl }) -> impl par ~env ~loc arg
  | _ -> apply par ~env ~loc func_v [: arg :] ~first_arg:0

(* Apply [func_v] to the elements of [args_vs] from index [first_arg] onwards *)
and apply ?(first_arg = 0) par ~env ~loc func_v args_vs =
  match Value.recursive_force par func_v with
  | Lambda lambda -> apply_lambda par ~env ~loc lambda args_vs ~first_arg
  | Builtin builtin -> apply_builtin par ~env ~loc func_v builtin args_vs ~first_arg
  | Attrs { attrs } as v ->
    (match Map.find_or_null attrs Ident.Predef.functor_ with
     | Null -> not_a_function ~loc v
     | This functor_ ->
       (* [set arg] is [set.__functor set arg] *)
       let res =
         try
           apply
             par
             ~env
             ~loc
             functor_
             [: func_v; Iarray.get args_vs first_arg :]
             ~first_arg:0
         with
         | Diagnostic.Error diagnostic ->
           Diagnostic.raise_with_note
             diagnostic
             "while calling a functor (an attribute set with a '__functor' attribute)"
       in
       if first_arg + 1 = Iarray.length args_vs
       then res
       else apply par ~env ~loc res args_vs ~first_arg:(first_arg + 1))
  | v -> not_a_function ~loc v

and not_a_function ~loc v =
  Diagnostic.raise
    ~loc
    ~notes:[ Value.describe_for_note v ]
    [%string "attempt to call something which is not a function but %{Value.type_name v}"]

(* A lambda with several arguments is the same as nested lambdas, [a: b: ...], so applying
   it to fewer arguments binds those, and is a lambda taking the rest *)
and apply_lambda
  par
  ~env
  ~loc
  { Value.Lambda.args = arg_names; body; env = lambda_env; loc = lambda_loc }
  args_vs
  ~first_arg
  =
  let nargs_in_lambda = Iarray.length arg_names in
  let nargs_in_apply = Iarray.length args_vs - first_arg in
  let nargs_bound = Int.min nargs_in_apply nargs_in_lambda in
  let lambda_env =
    let mutable lambda_env = lambda_env in
    (* TODO: do this in parallel? *)
    for i = 0 to nargs_bound - 1 do
      let value = Iarray.unsafe_get args_vs (first_arg + i) in
      lambda_env
      <- (match Iarray.unsafe_get arg_names i with
          | Plain _ -> Env.bind1 lambda_env value
          | Formals formals ->
            bind_formals par ~env:lambda_env ~loc ~lambda_loc formals value)
    done;
    lambda_env
  in
  if nargs_in_apply < nargs_in_lambda
  then
    Lambda
      { args = Iarray.sub arg_names ~pos:nargs_bound ~len:(nargs_in_lambda - nargs_bound)
      ; body
      ; env = lambda_env
      ; loc = lambda_loc
      }
  else (
    let res = eval par ~env:lambda_env body in
    if nargs_in_apply = nargs_in_lambda
    then res
    else
      (* over-application: apply the result to the remaining arguments *)
      apply par ~env ~loc res args_vs ~first_arg:(first_arg + nargs_in_lambda))

(* [env] with a frame for [formals], bound to [value]: the formals in order, then [as_] *)
and bind_formals
  par
  ~env
  ~loc
  ~lambda_loc
  ({ formals; ellipsis; as_ } : Ast.formals)
  value
  =
  let%tydi { attrs } =
    match Value.recursive_force par value with
    | Attrs attrs -> attrs
    | v ->
      Value.type_error ~loc ~labels:(defined_here ~loc ~lambda_loc) ~expected:"a set" v
  in
  if not ellipsis
  then
    Map.iter_keys attrs ~f:(fun name ->
      if not (Iarray.exists formals ~f:(fun formal -> Ident.equal formal.name name))
      then
        Diagnostic.raise
          ~loc
          ~labels:(defined_here ~loc ~lambda_loc)
          ("function called with unexpected argument "
           ^ Diagnostic.quote (Ident.name name)));
  (* Defaults can refer to any of the formals, and to [as_], so they're evaluated in the
     frame being made, which they reach through [frame] once it's set *)
  let uses_default ({ name; default } : Ast.formal) =
    match default with
    | Null -> false
    | This _ -> not (Map.mem attrs name)
  in
  let frame =
    if Iarray.exists formals ~f:uses_default
    then This (Set_once.Atomic.create ())
    else Null
  in
  let nformals = Iarray.length formals in
  let nslots =
    match as_ with
    | Null -> nformals
    | This _ -> nformals + 1
  in
  let values =
    Iarray.init nslots ~f:(fun i ->
      if i = nformals
      then value
      else (
        let%tydi { name; default } = Iarray.unsafe_get formals i in
        match Map.find_or_null attrs name with
        | This v -> v
        | Null ->
          (match default, frame with
           | Null, _ ->
             Diagnostic.raise
               ~loc
               ~labels:(defined_here ~loc ~lambda_loc)
               ("function called without required argument "
                ^ Diagnostic.quote (Ident.name name))
           | This default, This frame ->
             Value.thunk (fun par ->
               eval par ~env:(Set_once.Atomic.get_exn frame) default)
           | This _, Null -> assert false)))
  in
  let env = Env.bind env values in
  (match frame with
   | This frame -> Set_once.Atomic.set_exn frame env
   | Null -> ());
  env

and apply_builtin par ~env ~loc func_v (builtin : Builtin.t) args_vs ~first_arg =
  let arity =
    match builtin with
    | Builtin1 _ -> 1
    | Builtin2 _ -> 2
    | Builtin3 _ -> 3
  in
  let nargs_in_apply = Iarray.length args_vs - first_arg in
  if nargs_in_apply >= arity
  then (
    (* [nargs_in_apply >= arity], so these are in bounds *)
    let arg i = Iarray.unsafe_get args_vs (first_arg + i) in
    let res =
      match builtin with
      | Builtin1 { name = _; impl } -> impl par ~env ~loc (arg 0)
      | Builtin2 { name = _; impl } -> impl par ~env ~loc #(arg 0, arg 1)
      | Builtin3 { name = _; impl } -> impl par ~env ~loc #(arg 0, arg 1, arg 2)
    in
    if nargs_in_apply = arity
    then res
    else
      (* over-application: apply the result to the remaining arguments *)
      apply par ~env ~loc res args_vs ~first_arg:(first_arg + arity))
  else partially_apply ~env ~loc func_v ~arity args_vs ~first_arg

(* The attrs of an attrset, and the environment its bindings are evaluated in: [env], or
   for a recursive attrset (or a [let]), [env] with a frame of the attributes with static
   names, in [Ident.Map] order (see [Resolve]). Dynamic names are evaluated in that
   environment, but aren't in it. *)
and eval_attrset par ~env ~loc ~recursive bindings : #(Value.Attrs.t * Env.t) =
  (* The frame of a recursive attrset is made once the static attributes have been
     collected, so the bindings reach it through this *)
  let frame = if recursive then This (Set_once.Atomic.create ()) else Null in
  let binding_env () =
    match frame with
    | This frame -> Set_once.Atomic.get_exn frame
    | Null -> env
  in
  (* Like [delay ~env:(binding_env ())], but [binding_env ()] isn't available until the
     static attributes have been collected *)
  let delay_binding par (expr : Ast.expr) =
    match frame with
    | Null -> delay par ~env expr
    | This frame ->
      (match expr.desc with
       | Lit v -> v
       (* A variable from outside the attrset can be looked up now *)
       | Var { depth; index; ident = _ } when depth > 0 ->
         Env.lookup env ~depth:(depth - 1) ~index
       | _ -> Value.thunk (fun par -> eval par ~env:(Set_once.Atomic.get_exn frame) expr))
  in
  let already_defined ?labels ~loc (key : Ident.t) =
    Diagnostic.raise
      ?labels
      ~loc
      [%string "attribute %{Diagnostic.quote (Ident.name key)} already defined"]
  in
  let dynamic_already_defined ~loc (key : Ident.t) =
    Diagnostic.raise
      ~loc
      [%string "dynamic attribute %{Diagnostic.quote (Ident.name key)} already defined"]
  in
  (* Add the bindings [path = expr] in [entries] with static names to [m]. Bindings with
     the same name are grouped, so [a.b = 1; a.c = 2;] defines one [a]. [a.b = e] means
     [a = { b = e; }], so nested attrsets are lazy, with any dynamic names in them
     evaluated in [binding_env]. *)
  let rec add_static par m (entries : (Ast.attr list * Ast.expr) list) =
    let groups =
      List.filter_map entries ~f:(fun (path, expr) ->
        match path with
        | [] -> None
        | attr :: rest ->
          (match static_attr_name attr with
           | Null -> None
           | This key -> Some (key, (attr, (rest, expr)))))
      |> Ident.Map.of_alist_multi
    in
    Map.fold groups ~init:m ~f:(fun ~key ~data:group m ->
      let value =
        List.fold group ~init:None ~f:(fun value (_, (rest, expr)) ->
          match rest with
          | [] -> Some (delay_binding par expr)
          | _ :: _ -> value)
      in
      let nested, plain =
        List.partition_tf group ~f:(fun (_, (rest, _)) -> not (List.is_empty rest))
      in
      (* Where to report [key] being both a nested attrset and something else: at the
         first nested one's name, and the last plain one's, whose value is used *)
      let nested_loc =
        match nested with
        | ((attr : Ast.attr), _) :: _ -> attr.loc
        | [] -> loc
      in
      let plain_labels : Diagnostic.Label.t list =
        match List.last plain with
        | Some ((attr : Ast.attr), _) ->
          [ { loc = attr.loc; message = "also defined here" } ]
        | None -> []
      in
      let nested = List.map nested ~f:snd in
      let data =
        match value, nested with
        | Some value, [] -> value
        | _ ->
          Value.thunk (fun par ->
            let init =
              match Option.map ~f:(Value.recursive_force par) value with
              | None -> Ident.Map.empty
              | Some (Value.Attrs { attrs }) -> attrs
              | _ -> already_defined ~labels:plain_labels ~loc:nested_loc key
            in
            Value.Attrs { attrs = nested_attrs par ~init nested })
      in
      Map.set m ~key ~data)
    [@nontail]
  (* Add the bindings in [entries] with dynamic names to [m], evaluating their names in
     [name_env]. These are never merged with other bindings. *)
  and add_dynamic par ~name_env m (entries : (Ast.attr list * Ast.expr) list) =
    List.fold entries ~init:m ~f:(fun m (path, expr) ->
      match path with
      | [] -> m
      | attr :: rest ->
        (match static_attr_name attr with
         | This _ -> m
         | Null ->
           (match eval_binding_name par ~env:name_env attr with
            | Null -> m
            | This key ->
              let data =
                match rest with
                | [] -> delay_binding par expr
                | rest ->
                  Value.thunk (fun par ->
                    Value.Attrs
                      { attrs = nested_attrs par ~init:Ident.Map.empty [ rest, expr ] })
              in
              (match Map.add m ~key ~data with
               | `Ok m -> m
               | `Duplicate -> dynamic_already_defined ~loc:attr.loc key))))
    [@nontail]
  (* The attrs of a nested attrset, which nix evaluates like a non-recursive attrset in
     [binding_env]: static names first, then dynamic ones *)
  and nested_attrs par ~init entries =
    let m = add_static par init entries in
    add_dynamic par ~name_env:(binding_env ()) m entries
  in
  let entries =
    Iarray.fold_right bindings ~init:[] ~f:(fun binding entries ->
      match binding with
      | Plain (attrpath, expr) -> (Iarray.to_list attrpath, expr) :: entries
      | Inherit _ | Inherit_resolved _ | Inherit_from _ -> entries)
  in
  (* Static names first, so that they're in scope when evaluating dynamic names *)
  let static_attrs =
    (* TODO: parallel fold with recursive merge *)
    Iarray.fold
      bindings
      ~init:(add_static par Ident.Map.empty entries)
      ~f:(fun res binding ->
        match binding with
        | Plain _ -> res
        | Inherit attrs -> unresolved_inherit attrs
        | Inherit_resolved { attrs; values } ->
          (* Names in [inherit] are always static; nix rejects dynamic ones *)
          Iarray.foldi attrs ~init:res ~f:(fun i res (attr : Ast.attr) ->
            let ident = eval_attr par ~env attr in
            let data = delay par ~env (Iarray.unsafe_get values i) in
            match Map.add res ~key:ident ~data with
            | `Ok m -> m
            | `Duplicate -> already_defined ~loc:attr.loc ident)
          [@nontail]
        | Inherit_from { from; attrs } ->
          let from_loc = from.loc in
          let from = delay_binding par from in
          Iarray.fold attrs ~init:res ~f:(fun res (attr : Ast.attr) ->
            let ident = eval_attr par ~env attr in
            let attr_loc = attr.loc in
            let data =
              Value.thunk (fun par ->
                Value.Attrs.find_exn
                  (Value.to_attrs_exn par ~loc:from_loc from)
                  ~loc:attr_loc
                  ident)
            in
            match Map.add res ~key:ident ~data with
            | `Ok m -> m
            | `Duplicate -> already_defined ~loc:attr_loc ident)
          [@nontail])
  in
  let binding_env =
    match frame with
    | Null -> env
    | This frame ->
      let frame_env = Env.bind env (map_data static_attrs) in
      Set_once.Atomic.set_exn frame frame_env;
      frame_env
  in
  #( { Value.Attrs.attrs = add_dynamic par ~name_env:binding_env static_attrs entries }
   , binding_env )

(* The name of [attr], if it doesn't depend on evaluation. [Resolve] has made every such
   name an [Ident_attr]. *)
and static_attr_name (attr : Ast.attr) : Ident.t or_null =
  match attr.name with
  | Ident_attr i -> This i
  | String_attr _ -> Null

(* The name bound by a binding in an attrset, or [Null] if the binding should be skipped.
   A dynamic name like [${e}] that evaluates to [null] skips the binding.

   [${e}] is represented the same way as ["${e}"], so this also skips ["${e}"] bindings
   where [e] is [null], which nix rejects as it can't coerce [null] to a string. *)
and eval_binding_name par ~env (attr : Ast.attr) : Ident.t or_null =
  match attr.name with
  | String_attr [: Interp expr :] ->
    (match Value.recursive_force par (eval par ~env expr) with
     | Null -> Null
     | v ->
       let #(s, context) =
         coerce_to_string_with_context
           par
           ~env
           ~loc:expr.loc
           ~kind:Value.Coercion_kind.for_string_interpolation
           v
       in
       Value.check_no_context ~loc:expr.loc s context;
       This (Ident.of_string s))
  | _ -> This (eval_attr par ~env attr)

and eval_attr par ~env (attr : Ast.attr) =
  match attr.name with
  | Ident_attr i -> i
  | String_attr parts ->
    let #(s, context) = eval_string_parts par ~env parts in
    (* Attribute names can't refer to store paths *)
    Value.check_no_context ~loc:attr.loc s context;
    Ident.of_string s

and eval_interp par ~env (expr : Ast.expr) : Value.t =
  eval ~env par expr
  |> coerce_to_string_value
       par
       ~env
       ~loc:expr.loc
       ~kind:Value.Coercion_kind.for_string_interpolation

and eval_string_parts par ~env parts : #(string * String_context.t or_null) =
  (* Forking only helps with more than one interpolation *)
  if Iarray.count parts ~f:is_interp <= 1
  then (
    let value =
      match first_interp parts 0 with
      | Null -> Value.Null
      | This expr -> eval_interp par ~env expr
    in
    #(concat_parts parts ~value_at:(fun _ -> value), Value.context value))
  else (
    let values =
      parts
      |> Parallel.Arrays.Iarray.of_iarray
      |> Parallel.Arrays.Iarray.map par ~f:(fun par (part : Ast.string_part) ->
        match part with
        | Lit _ -> Value.Null
        | Interp expr -> eval_interp par ~env expr)
      |> Parallel.Arrays.Iarray.to_iarray
    in
    let context =
      Iarray.fold values ~init:Null ~f:(fun acc v ->
        String_context.union_or_null acc (Value.context v))
    in
    #(concat_parts parts ~value_at:(fun i -> Iarray.unsafe_get values i), context))

(* Nix's [+], where the first operand decides what it does. A number adds, and a path
   concatenates paths. A string concatenates strings, coercing the second operand as
   interpolation does. Anything else, such as an attrset with an [outPath], concatenates
   strings too, but without importing paths into the store. *)
and plus par ~env ~loc lhs_v rhs_v =
  let lhs_v = Value.recursive_force par lhs_v in
  let rhs_v = Value.recursive_force par rhs_v in
  match lhs_v, rhs_v with
  | (String _ | String_with_context _), (String _ | String_with_context _) ->
    Value.plus par ~loc lhs_v rhs_v
  | (String _ | String_with_context _), _ ->
    concat_coerced
      par
      ~env
      ~loc
      ~kind:Value.Coercion_kind.for_string_interpolation
      lhs_v
      rhs_v
  | Attrs _, _ ->
    concat_coerced
      par
      ~env
      ~loc
      ~kind:Value.Coercion_kind.without_importing_paths
      lhs_v
      rhs_v
  | Path path, _ ->
    let #(s, context) =
      coerce_to_string_with_context
        par
        ~env
        ~loc
        ~kind:Value.Coercion_kind.without_importing_paths
        rhs_v
    in
    (match context with
     | Null -> ()
     | This _ ->
       Diagnostic.raise
         ~loc
         "a string that refers to a store path cannot be appended to a path");
    Path
      (File_path.Absolute.of_string (File_path.Absolute.to_string path ^ s)
       |> File_path.Absolute.simplify_dot_and_dot_dot_naively)
  | _ -> Value.plus par ~loc lhs_v rhs_v

and concat_coerced par ~env ~loc ~kind v1 v2 =
  let #(s1, context1) = coerce_to_string_with_context par ~env ~loc ~kind v1 in
  let #(s2, context2) = coerce_to_string_with_context par ~env ~loc ~kind v2 in
  Value.create_string_with_context
    (s1 ^ s2)
    (String_context.union_or_null context1 context2)

and coerce_to_string_value par ~env ~loc ~kind v : Value.t =
  let v = Value.recursive_force par v in
  if Value.is_string v
  then v
  else (
    let #(s, context) = coerce_to_string_with_context par ~env ~loc ~kind v in
    Value.create_string_with_context s context)

and coerce_to_string par ~env ~loc ~kind v =
  let #(s, _context) = coerce_to_string_with_context par ~env ~loc ~kind v in
  s

and coerce_to_string_with_context
  par
  ~env
  ~loc
  ~(kind : Value.Coercion_kind.t)
  (v : Value.t)
  : #(string * String_context.t or_null)
  =
  let v = Value.recursive_force par v in
  let no_context s = #(s, Null) in
  let cannot_coerce what =
    match
      Diagnostic.raise
        ~loc
        ~notes:[ Value.describe_for_note v ]
        [%string "cannot coerce %{what} to a string"]
    with
    | (_ : Nothing.t) -> .
  in
  match Value.string_or_null v with
  | This s -> #(s, Value.context v)
  | Null ->
    (match v with
     | Path _ when kind.import_paths ->
       (match
          Diagnostic.raise ~loc "TODO: importing paths into the store isn't implemented"
        with
        | (_ : Nothing.t) -> .)
     | Path p -> no_context (File_path.Absolute.to_string p)
     | Attrs { attrs } as self ->
       (match Map.find attrs Ident.Predef.to_string with
        | Some to_string ->
          apply par ~env ~loc to_string [: self :]
          |> coerce_to_string_with_context par ~env ~loc ~kind
        | None ->
          (match Map.find attrs Ident.Predef.out_path with
           | Some out_path -> coerce_to_string_with_context par ~env ~loc ~kind out_path
           | None -> cannot_coerce "a set"))
     | True when kind.strong -> no_context "1"
     | (False | Null) when kind.strong -> no_context ""
     | Integer i when kind.strong -> no_context (I64.to_string i)
     | Float f when kind.strong -> no_context (sprintf "%f" f)
     | List elts when kind.strong ->
       (* Each element as a string value, except that empty lists are kept as they are,
          since no space follows them. A non-empty list is coerced to a string, so a list
          in [values] is empty. *)
       let values =
         elts
         |> Parallel.Arrays.Iarray.of_iarray
         |> Parallel.Arrays.Iarray.map par ~f:(fun par elt ->
           match Value.recursive_force par elt with
           | List l as empty when Iarray.is_empty l -> empty
           | elt -> coerce_to_string_value par ~env ~loc ~kind elt)
         |> Parallel.Arrays.Iarray.to_iarray
       in
       let n = Iarray.length values in
       let chars (v : Value.t) =
         match Value.string_or_null v with
         | This s -> s
         | Null -> ""
       in
       (* Elements are separated by spaces, except after empty lists *)
       let has_space_after i =
         i < n - 1
         &&
         match Iarray.unsafe_get values i with
         | List _ -> false
         | _ -> true
       in
       let length =
         Iarray.foldi values ~init:0 ~f:(fun i length v ->
           length + String.length (chars v) + Bool.to_int (has_space_after i))
       in
       let buf = Bytes.create length in
       let (_ : int) =
         Iarray.foldi values ~init:0 ~f:(fun i pos v ->
           let s = chars v in
           Bytes.From_string.blit
             ~src:s
             ~src_pos:0
             ~dst:buf
             ~dst_pos:pos
             ~len:(String.length s);
           let pos = pos + String.length s in
           if has_space_after i
           then (
             Bytes.set buf pos ' ';
             pos + 1)
           else pos)
       in
       let context =
         Iarray.fold values ~init:Null ~f:(fun context v ->
           String_context.union_or_null context (Value.context v))
       in
       #(Bytes.unsafe_to_string ~no_mutation_while_string_reachable:buf, context)
     | Null -> cannot_coerce "null"
     | True | False -> cannot_coerce "a Boolean"
     | Integer _ -> cannot_coerce "an integer"
     | Float _ -> cannot_coerce "a float"
     | List _ -> cannot_coerce "a list"
     | Lambda _ | Builtin _ -> cannot_coerce "a function"
     | String _ | String_with_context _ | Thunk _ -> assert false)

and coerce_to_path par ~env ~loc (v : Value.t) =
  match Value.recursive_force par v with
  | Path p -> p
  | v ->
    let s =
      coerce_to_string par ~env ~loc ~kind:{ strong = false; import_paths = false } v
    in
    if not (String.is_prefix s ~prefix:"/")
    then
      Diagnostic.raise
        ~loc
        [%string "string %{Diagnostic.quote s} doesn't represent an absolute path"];
    (* [.], [..] and repeated slashes are removed without looking at the filesystem *)
    let parts =
      String.split s ~on:'/'
      |> List.fold ~init:[] ~f:(fun parts part ->
        match part, parts with
        | ("" | "."), _ -> parts
        | "..", [] -> []
        | "..", _ :: parent -> parent
        | part, _ -> part :: parts)
      |> List.rev
    in
    File_path.Absolute.of_string ("/" ^ String.concat ~sep:"/" parts)

and thunk ~env expr = Value.thunk (fun par -> eval par ~env expr)

(* Evaluate [expr] if doing so is cheap and can't raise or fail to terminate *)
and eval_cheap par ~env (expr : Ast.expr) : Value.t or_null =
  match expr.desc with
  | Lit v -> This v
  | Lam _ -> This (eval par ~env expr)
  (* Looking up an identifier bound by [with] forces the attrset *)
  | Var { depth; index; ident = _ } -> This (Env.lookup env ~depth ~index)
  | _ -> Null

(* Like [thunk], but evaluate [expr] immediately if that's cheap, to avoid allocating a
   thunk *)
and delay par ~env (expr : Ast.expr) =
  match eval_cheap par ~env expr with
  | This v -> v
  | Null -> thunk ~env expr
;;

let maybe_autocall par ~loc value ~args =
  match Value.recursive_force par value with
  | Lambda ({ args = lambda_args; body = _; env = _ } as lambda)
    when Iarray.length lambda_args >= 1 ->
    let arg1 = Iarray.unsafe_get lambda_args 0 in
    (match arg1 with
     | Formals formals ->
       let autocall_args =
         Map.filter_keys args ~f:(fun arg_name ->
           Iarray.exists formals.formals ~f:(fun { name; default = _ } ->
             Ident.equal arg_name name))
       in
       apply_lambda
         par
         ~env:(Env.create ~directory:File_path.Absolute.root)
         ~loc
         lambda
         [: Attrs { attrs = autocall_args } :]
         ~first_arg:0
     | _ -> value)
  | _ -> value
;;

let apply par ~env ~loc func args = apply par ~env ~loc func args

let eval par ~env expr =
  match (env : Env.t) with
  | Root { toplevel; directory = _ } -> eval par ~env (Resolve.expr ~toplevel expr)
  | Frame1 _ | Frame _ -> raise_s [%message "Eval.eval: the environment has frames"]
;;
