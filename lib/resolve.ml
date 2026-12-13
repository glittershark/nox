open! Core
open! Import

(* The scopes around an expression, innermost first, each of which is a frame at runtime,
   ending at the toplevel *)
type scope =
  | Toplevel of Value.t Ident.Id_table.t
  | Arg of
      { name : Ident.t (** A plain function argument, in slot 0 *)
      ; parent : scope
      }
  | Formals of
      { formals : Ast.formals (** The formals in order, then [as_] *)
      ; parent : scope
      }
  | Bindings of
      { names : Ident.t iarray
      (** The attributes of a [let] or a recursive attrset with static names, sorted and
          without duplicates, so each one's slot is its index *)
      ; parent : scope
      }
  | With of { parent : scope }

let already_resolved () =
  raise_s [%message "Resolve.expr: the expression has already been resolved"]
;;

(* [arr] with [f] applied to each element, or [arr] itself if [f] returns every element
   unchanged, so that resolving parts of the tree without variables doesn't copy them. [f]
   is applied to each element once, in order. *)
let map_sharing (arr : 'a iarray) ~(f : 'a -> 'a) =
  let n = Iarray.length arr in
  let copy_from i first_changed =
    let out = Array.create ~len:n first_changed in
    for j = 0 to i - 1 do
      out.(j) <- Iarray.unsafe_get arr j
    done;
    for j = i + 1 to n - 1 do
      out.(j) <- f (Iarray.unsafe_get arr j)
    done;
    Iarray.unsafe_of_array__promise_no_mutation out
  in
  let rec find_change i =
    if i = n
    then arr
    else (
      let x = Iarray.unsafe_get arr i in
      let y = f x in
      if phys_equal x y then find_change (i + 1) else copy_from i y)
  in
  find_change 0 [@nontail]
;;

(* The slot of [ident] in a frame of [formals]. A later name takes precedence, as when
   binding them. *)
let formals_slot ({ formals; as_; ellipsis = _ } : Ast.formals) ident : int or_null =
  match as_ with
  | This as_ when Ident.equal as_ ident -> This (Iarray.length formals)
  | _ ->
    let rec go i =
      if i < 0
      then Null
      else if Ident.equal (Iarray.unsafe_get formals i).name ident
      then This i
      else go (i - 1)
    in
    go (Iarray.length formals - 1)
;;

let rec bindings_slot names ident ~lo ~hi : int or_null =
  if lo >= hi
  then Null
  else (
    let mid = (lo + hi) / 2 in
    let c = Ident.compare ident (Iarray.unsafe_get names mid) in
    if c = 0
    then This mid
    else if c < 0
    then bindings_slot names ident ~lo ~hi:mid
    else bindings_slot names ident ~lo:(mid + 1) ~hi)
;;

(* The depths of the [with]s in [scope], innermost first *)
let with_depths scope =
  let rec count scope n =
    match scope with
    | Toplevel _ -> n
    | With { parent } -> count parent (n + 1)
    | Arg { parent; _ } | Formals { parent; _ } | Bindings { parent; _ } -> count parent n
  in
  match count scope 0 with
  | 0 -> [::]
  | n ->
    let depths = Array.create ~len:n 0 in
    let rec fill scope ~depth ~i =
      match scope with
      | Toplevel _ -> ()
      | With { parent } ->
        depths.(i) <- depth;
        fill parent ~depth:(depth + 1) ~i:(i + 1)
      | Arg { parent; _ } | Formals { parent; _ } | Bindings { parent; _ } ->
        fill parent ~depth:(depth + 1) ~i
    in
    fill scope ~depth:0 ~i:0;
    Iarray.unsafe_of_array__promise_no_mutation depths
;;

let rec lookup ~start scope ident ~depth : Ast.expr_desc =
  let found (slot : int or_null) ~parent : Ast.expr_desc =
    match slot with
    | This index -> Var { ident; depth; index }
    | Null -> lookup ~start parent ident ~depth:(depth + 1)
  in
  match scope with
  | Toplevel toplevel ->
    (match Ident.Id_table.find toplevel ident with
     | This v -> Lit v
     | Null -> With_var { ident; withs = with_depths start })
  | Arg { name; parent } ->
    found (if Ident.equal name ident then This 0 else Null) ~parent
  | Formals { formals; parent } -> found (formals_slot formals ident) ~parent
  | Bindings { names; parent } ->
    found (bindings_slot names ident ~lo:0 ~hi:(Iarray.length names)) ~parent
  | With { parent } -> lookup ~start parent ident ~depth:(depth + 1)
;;

let ident scope ident = lookup ~start:scope scope ident ~depth:0

(* The name of [attr], if it doesn't depend on evaluation *)
let static_name (attr : Ast.attr) : Ident.t or_null =
  match attr.name with
  | Ident_attr ident -> This ident
  | String_attr [: Lit s :] -> This (Ident.of_string s)
  | String_attr parts ->
    if Iarray.for_all parts ~f:(function
         | Lit _ -> true
         | Interp _ -> false)
    then (
      let buf = Buffer.create 16 in
      Iarray.iter parts ~f:(function
        | Lit s -> Buffer.add_string buf s
        | Interp _ -> assert false);
      This (Ident.of_string (Buffer.contents buf)))
    else Null
;;

(* The names in the frame of a [let] or a recursive attrset: its attributes with static
   names, sorted, without duplicates *)
let binding_names ~in_let (bindings : Ast.bindings) =
  let max_names =
    Iarray.fold bindings ~init:0 ~f:(fun n binding ->
      match binding with
      | Plain _ -> n + 1
      | Inherit attrs | Inherit_from { attrs; from = _ } -> n + Iarray.length attrs
      | Inherit_resolved _ -> already_resolved ())
  in
  if max_names = 0
  then [::]
  else (
    let names = Array.create ~len:max_names Ident.Predef.value in
    let mutable len = 0 in
    for i = 0 to Iarray.length bindings - 1 do
      match Iarray.unsafe_get bindings i with
      | Plain (path, _) ->
        let attr = Iarray.get path 0 in
        (match static_name attr with
         | This name ->
           names.(len) <- name;
           len <- len + 1
         | Null ->
           (* Dynamic names are evaluated after the frame is made, so aren't in it *)
           if in_let
           then Diagnostic.raise ~loc:attr.loc "dynamic attributes not allowed in let")
      | Inherit attrs | Inherit_from { attrs; from = _ } ->
        for j = 0 to Iarray.length attrs - 1 do
          let attr = Iarray.unsafe_get attrs j in
          match static_name attr with
          | This name ->
            names.(len) <- name;
            len <- len + 1
          | Null ->
            Diagnostic.raise ~loc:attr.loc "dynamic attributes not allowed in inherit"
        done
      | Inherit_resolved _ -> already_resolved ()
    done;
    Array.sort names ~pos:0 ~len ~compare:Ident.compare;
    (* Remove duplicates, like [a.b = 1; a.c = 2;] *)
    let mutable unique = Int.min len 1 in
    for i = 1 to len - 1 do
      if not (Ident.equal names.(i) names.(unique - 1))
      then (
        names.(unique) <- names.(i);
        unique <- unique + 1)
    done;
    let names =
      if unique = max_names then names else Array.sub names ~pos:0 ~len:unique
    in
    Iarray.unsafe_of_array__promise_no_mutation names)
;;

let rec expr scope (e : Ast.expr) : Ast.expr =
  let unchanged_if cond (desc : Ast.expr_desc) : Ast.expr =
    if cond then e else { e with desc }
  in
  match e.desc with
  | Lit _ -> e
  | Ident i -> { e with desc = ident scope i }
  | Var _ | With_var _ -> already_resolved ()
  | String_lit { parts } ->
    let parts' = string_parts scope parts in
    unchanged_if (phys_equal parts parts') (String_lit { parts = parts' })
  | Path_lit { parts } ->
    let parts' = string_parts scope parts in
    unchanged_if (phys_equal parts parts') (Path_lit { parts = parts' })
  | Bin_op { lhs; op; rhs } ->
    let lhs' = expr scope lhs in
    let rhs' = expr scope rhs in
    unchanged_if
      (phys_equal lhs lhs' && phys_equal rhs rhs')
      (Bin_op { lhs = lhs'; op; rhs = rhs' })
  | Has_attr { scrutinee; attr_path } ->
    let scrutinee' = expr scope scrutinee in
    let attr_path' = attrs scope attr_path in
    unchanged_if
      (phys_equal scrutinee scrutinee' && phys_equal attr_path attr_path')
      (Has_attr { scrutinee = scrutinee'; attr_path = attr_path' })
  | Not operand ->
    let operand' = expr scope operand in
    unchanged_if (phys_equal operand operand') (Not operand')
  | Negate operand ->
    let operand' = expr scope operand in
    unchanged_if (phys_equal operand operand') (Negate operand')
  | If { cond; then_; else_ } ->
    let cond' = expr scope cond in
    let then_' = expr scope then_ in
    let else_' = expr scope else_ in
    unchanged_if
      (phys_equal cond cond' && phys_equal then_ then_' && phys_equal else_ else_')
      (If { cond = cond'; then_ = then_'; else_ = else_' })
  | Apply { func; args } ->
    let func' = expr scope func in
    let args' = map_sharing args ~f:(fun arg -> expr scope arg) in
    unchanged_if
      (phys_equal func func' && phys_equal args args')
      (Apply { func = func'; args = args' })
  | Let { bindings; body } ->
    let inner =
      Bindings { names = binding_names ~in_let:true bindings; parent = scope }
    in
    let bindings = resolve_bindings ~outer:scope ~inner bindings in
    { e with desc = Let { bindings; body = expr inner body } }
  | Lam { args; body; args_loc } ->
    (* Each argument has its own frame, inside the previous one's *)
    let inner = stack_ (ref scope) in
    let args' =
      map_sharing args ~f:(fun (arg : Ast.argument) : Ast.argument ->
        match arg with
        | Plain name ->
          inner := Arg { name; parent = !inner };
          arg
        | Formals ({ formals; ellipsis; as_ } as arg_formals) ->
          (* Defaults can refer to any of the formals *)
          let scope = Formals { formals = arg_formals; parent = !inner } in
          inner := scope;
          let formals' =
            map_sharing formals ~f:(fun ({ name; default } as formal) : Ast.formal ->
              match default with
              | Null -> formal
              | This default ->
                let default' = expr scope default in
                if phys_equal default default'
                then formal
                else { name; default = This default' })
          in
          if phys_equal formals formals'
          then arg
          else Formals { formals = formals'; ellipsis; as_ })
    in
    let body' = expr !inner body in
    unchanged_if
      (phys_equal args args' && phys_equal body body')
      (Lam { args = args'; body = body'; args_loc })
  | List elts ->
    let elts' = map_sharing elts ~f:(fun elt -> expr scope elt) in
    unchanged_if (phys_equal elts elts') (List elts')
  | Attrset { attrs = bindings; recursive } ->
    let inner =
      if recursive
      then Bindings { names = binding_names ~in_let:false bindings; parent = scope }
      else scope
    in
    let bindings' = resolve_bindings ~outer:scope ~inner bindings in
    unchanged_if
      (phys_equal bindings bindings')
      (Attrset { attrs = bindings'; recursive })
  | Select { source; path; default } ->
    let source' = expr scope source in
    let path' = attrs scope path in
    let default', default_unchanged =
      match default with
      | Null -> Null, true
      | This d ->
        let d' = expr scope d in
        This d', phys_equal d d'
    in
    unchanged_if
      (phys_equal source source' && phys_equal path path' && default_unchanged)
      (Select { source = source'; path = path'; default = default' })
  | With { attrs; body } ->
    let attrs' = expr scope attrs in
    let body' = expr (With { parent = scope }) body in
    unchanged_if
      (phys_equal attrs attrs' && phys_equal body body')
      (With { attrs = attrs'; body = body' })
  | Assert { cond; body } ->
    let cond' = expr scope cond in
    let body' = expr scope body in
    unchanged_if
      (phys_equal cond cond' && phys_equal body body')
      (Assert { cond = cond'; body = body' })

and string_parts scope parts =
  map_sharing parts ~f:(fun (part : Ast.string_part) : Ast.string_part ->
    match part with
    | Lit _ -> part
    | Interp e ->
      let e' = expr scope e in
      if phys_equal e e' then part else Interp e')

and attr scope (attr : Ast.attr) : Ast.attr =
  match attr.name with
  | Ident_attr _ -> attr
  | String_attr parts ->
    (match static_name attr with
     | This name -> { attr with name = Ident_attr name }
     | Null ->
       let parts' = string_parts scope parts in
       if phys_equal parts parts' then attr else { attr with name = String_attr parts' })

and attrs scope path = map_sharing path ~f:(fun a -> attr scope a)

(* The bindings of a [let] or an attrset, which are evaluated in [inner], except for
   [inherit]s, which look their attributes up in [outer], the scope around them *)
and resolve_bindings ~outer ~inner (bindings : Ast.bindings) =
  map_sharing bindings ~f:(fun (binding : Ast.binding) : Ast.binding ->
    match binding with
    | Plain (path, e) ->
      let path' = attrs inner path in
      let e' = expr inner e in
      if phys_equal path path' && phys_equal e e' then binding else Plain (path', e')
    | Inherit inherited ->
      let inherited = attrs outer inherited in
      Inherit_resolved
        { attrs = inherited
        ; values =
            Iarray.map inherited ~f:(fun (attr : Ast.attr) : Ast.expr ->
              match attr.name with
              | Ident_attr name -> { desc = ident outer name; loc = attr.loc }
              | String_attr _ ->
                Diagnostic.raise ~loc:attr.loc "dynamic attributes not allowed in inherit")
        }
    | Inherit_from { from; attrs = inherited } ->
      let from' = expr inner from in
      let inherited' = attrs outer inherited in
      if phys_equal from from' && phys_equal inherited inherited'
      then binding
      else Inherit_from { from = from'; attrs = inherited' }
    | Inherit_resolved _ -> already_resolved ())
;;

let expr ~toplevel e = expr (Toplevel toplevel) e
