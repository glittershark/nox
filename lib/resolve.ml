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
      | Inherit attrs | Inherit_from { attrs; from = _ } -> n + Iarray.length attrs)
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

(* [bindings] with the attrset literals that define the same name merged, as Nix does when
   parsing. [a = { x = 1; }; a.y = 2; a = { z = 3; };] is [a = { x = 1; y = 2; z = 3; };].

   The merged attrset is recursive if the first definition is a recursive literal. The
   other definitions are then in its scope, so [y] in [a = rec { x = 1; }; a.y = x;] is 1.
   If a later literal is recursive, that's ignored.

   This only merges one level. Resolving the merged attrset merges the ones in it. Names
   whose definitions aren't all literals or longer paths are left alone. *)
let merge_literals (bindings : Ast.bindings) : Ast.bindings =
  let is_literal (e : Ast.expr) =
    match e.desc with
    | Attrset _ -> true
    | _ -> false
  in
  let can_merge (binding : Ast.binding) =
    match binding with
    | Plain (path, e) -> Iarray.length path > 1 || is_literal e
    | Inherit _ | Inherit_from _ -> false
  in
  let has_literal (binding : Ast.binding) =
    match binding with
    | Plain (_, e) -> is_literal e
    | Inherit _ | Inherit_from _ -> false
  in
  let name (binding : Ast.binding) : Ident.t or_null =
    match binding with
    | Plain (path, _) -> static_name (Iarray.get path 0)
    | Inherit _ | Inherit_from _ -> Null
  in
  (* Most bindings have nothing to merge, which this finds without grouping them *)
  if Iarray.count bindings ~f:can_merge < 2 || not (Iarray.exists bindings ~f:has_literal)
  then bindings
  else (
    (* The bindings of each name, last first *)
    let groups =
      Iarray.fold
        bindings
        ~init:(Map.empty (module Ident))
        ~f:(fun groups binding ->
          match name binding with
          | Null -> groups
          | This key -> Map.add_multi groups ~key ~data:binding)
    in
    let merged =
      Map.filter groups ~f:(fun group ->
        List.length group > 1
        && List.for_all group ~f:can_merge
        && List.exists group ~f:has_literal)
    in
    let merge group : Ast.binding =
      let attrs =
        List.concat_map group ~f:(fun (binding : Ast.binding) ->
          match binding with
          | Plain ([: _ :], { desc = Attrset { attrs; recursive = _ }; loc = _ }) ->
            Iarray.to_list attrs
          | Plain (path, e) ->
            let rest = Iarray.sub path ~pos:1 ~len:(Iarray.length path - 1) in
            (* Attributes are defined where the whole path starts *)
            let start = (Iarray.get path 0).loc in
            let rest =
              Iarray.mapi rest ~f:(fun i (attr : Ast.attr) ->
                if i = 0 then { attr with loc = Location.span start attr.loc } else attr)
            in
            [ Ast.Plain (rest, e) ]
          | Inherit _ | Inherit_from _ -> assert false)
        |> Iarray.of_list
      in
      match (List.hd_exn group : Ast.binding) with
      | Plain (path, first) ->
        let recursive =
          match first.desc with
          | Attrset { recursive; attrs = _ } -> recursive && Iarray.length path = 1
          | _ -> false
        in
        Plain ([: Iarray.get path 0 :], { first with desc = Attrset { attrs; recursive } })
      | Inherit _ | Inherit_from _ -> assert false
    in
    if Map.is_empty merged
    then bindings
    else
      (* Each merged binding replaces the first one that it's made from *)
      Iarray.to_list bindings
      |> List.filter_map ~f:(fun binding ->
        match name binding with
        | Null -> Some binding
        | This name ->
          (match Map.find merged name with
           | None -> Some binding
           | Some group ->
             let group = List.rev group in
             if phys_equal (List.hd_exn group) binding then Some (merge group) else None))
      |> Iarray.of_list)
;;

(* A binding of a [let] or an attrset, while [layout] groups them *)
module Entry = struct
  type value =
    | Binding of Ast.expr (** [path = e] *)
    | Inherit of Ast.binding_value
    (** [inherit] or [inherit (e)], whose [path] is one name *)

  type t =
    { path : Ast.attr iarray
    ; value : value
    ; index : int (** The position in the bindings, which orders those with one name *)
    }

  let dummy =
    { path = [::]
    ; value =
        Inherit
          (Inherited_from { source = 0; source_loc = Location.none; loc = Location.none })
    ; index = 0
    }
  ;;

  (* The name at [depth], or [Null] if it's dynamic *)
  let name t ~depth : Ident.t or_null =
    match (Iarray.get t.path depth).name with
    | Ident_attr name -> This name
    | String_attr _ -> Null
  ;;

  (* Whether there are more names after the one at [depth] *)
  let is_nested t ~depth = Iarray.length t.path > depth + 1

  (* Grouped by their names at [depth], dynamic ones last. A name's plain bindings and
     [inherit]s come before its nested ones, and otherwise they're in order. *)
  let compare ~depth a b =
    match name a ~depth, name b ~depth with
    | This x, This y ->
      let c = Ident.compare x y in
      if c <> 0
      then c
      else (
        let c = Bool.compare (is_nested a ~depth) (is_nested b ~depth) in
        if c <> 0 then c else Int.compare a.index b.index)
    | This _, Null -> -1
    | Null, This _ -> 1
    | Null, Null -> Int.compare a.index b.index
  ;;
end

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
    let bindings = merge_literals bindings in
    let inner =
      Bindings { names = binding_names ~in_let:true bindings; parent = scope }
    in
    let layout = layout ~outer:scope ~inner bindings in
    { e with desc = Let_resolved { layout; body = expr inner body } }
  | Attrset_resolved _ | Let_resolved _ -> already_resolved ()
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
            map_sharing formals ~f:(fun ({ name; loc; default } as formal) : Ast.formal ->
              match default with
              | Null -> formal
              | This default ->
                let default' = expr scope default in
                if phys_equal default default'
                then formal
                else { name; loc; default = This default' })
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
    let bindings = merge_literals bindings in
    let inner =
      if recursive
      then Bindings { names = binding_names ~in_let:false bindings; parent = scope }
      else scope
    in
    { e with
      desc = Attrset_resolved { layout = layout ~outer:scope ~inner bindings; recursive }
    }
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

(* The layout of the bindings of a [let] or an attrset (see [Ast.layout]). They're
   evaluated in [inner], except for [inherit]s, which look their names up in [outer], the
   scope around them. *)
and layout ~outer ~inner (bindings : Ast.bindings) : Ast.layout =
  let n_entries, n_sources =
    Iarray.fold bindings ~init:(0, 0) ~f:(fun (n, sources) binding ->
      match binding with
      | Plain _ -> n + 1, sources
      | Inherit names -> n + Iarray.length names, sources
      | Inherit_from { attrs; from = _ } -> n + Iarray.length attrs, sources + 1)
  in
  let entries = Array.create ~len:n_entries Entry.dummy in
  let n = stack_ (ref 0) in
  let add path value =
    entries.(!n) <- { path; value; index = !n };
    incr n
  in
  let add_inherited names ~(value : Ast.attr -> Ident.t -> Ast.binding_value) =
    Iarray.iter (attrs outer names) ~f:(fun (attr : Ast.attr) ->
      match attr.name with
      | Ident_attr name -> add [: attr :] (Inherit (value attr name))
      | String_attr _ ->
        Diagnostic.raise ~loc:attr.loc "dynamic attributes not allowed in inherit")
    [@nontail]
  in
  let sources = Vec.create ~initial_capacity:n_sources () in
  Iarray.iter bindings ~f:(fun (binding : Ast.binding) ->
    match binding with
    | Plain (path, e) -> add (attrs inner path) (Binding (expr inner e))
    | Inherit names ->
      add_inherited names ~value:(fun attr name ->
        Inherited { desc = ident outer name; loc = attr.loc })
    | Inherit_from { from; attrs = names } ->
      let source = Vec.length sources in
      Vec.push_back sources (expr inner from);
      add_inherited names ~value:(fun attr _ ->
        Inherited_from { source; source_loc = from.loc; loc = attr.loc }));
  group_bindings
    entries
    ~depth:0
    ~pos:0
    ~len:n_entries
    ~inherit_sources:(Vec.to_iarray sources)

(* The layout of [entries.(pos) .. entries.(pos + len - 1)], using their names from
   [depth] on, which sorts them. Bindings with the same static name are grouped, so
   [a.b = 1; a.c = 2;] defines one [a], and the last of several [a = e] is used. An
   inherited name can't be bound any other way. *)
and group_bindings (entries : Entry.t array) ~depth ~pos ~len ~inherit_sources
  : Ast.layout
  =
  Array.sort entries ~pos ~len ~compare:(Entry.compare ~depth);
  let stop = pos + len in
  let static_stop =
    let rec find i =
      if i < stop && Entry.name entries.(i) ~depth |> Or_null.is_this
      then find (i + 1)
      else i
    in
    find pos
  in
  let same_name i j =
    match Entry.name entries.(i) ~depth, Entry.name entries.(j) ~depth with
    | This a, This b -> Ident.equal a b
    | _ -> assert false
  in
  (* Nix's position for each attribute of a path is where the path starts *)
  let path_loc ({ path; value = _; index = _ } : Entry.t) = (Iarray.get path 0).loc in
  let first_defined ~start ~stop =
    let mutable first = entries.(start) in
    for i = start + 1 to stop - 1 do
      if entries.(i).index < first.index then first <- entries.(i)
    done;
    path_loc first
  in
  (* Where each group starts, then [static_stop] *)
  let group_starts =
    let mutable n_groups = 0 in
    for i = pos to static_stop - 1 do
      if i = pos || not (same_name (i - 1) i) then n_groups <- n_groups + 1
    done;
    let starts = Array.create ~len:(n_groups + 1) static_stop in
    let mutable group = 0 in
    for i = pos to static_stop - 1 do
      if i = pos || not (same_name (i - 1) i)
      then (
        starts.(group) <- i;
        group <- group + 1)
    done;
    starts
  in
  let nested_layout ~pos ~len =
    group_bindings entries ~depth:(depth + 1) ~pos ~len ~inherit_sources:[::]
  in
  let group_value ~start ~stop : Ast.binding_value =
    let rec last_inherit i =
      if i < start
      then Null
      else (
        match entries.(i).value with
        | Inherit _ -> This i
        | Binding _ -> last_inherit (i - 1))
    in
    match last_inherit (stop - 1) with
    | This i when stop - start = 1 ->
      (match entries.(i).value with
       | Inherit value -> value
       | Binding _ -> assert false)
    | This i ->
      let name = Entry.name entries.(i) ~depth |> Or_null.value_exn in
      Diagnostic.raise
        ~loc:(Iarray.get entries.(i).path depth).loc
        [%string "attribute %{Diagnostic.quote (Ident.name name)} already defined"]
    | Null ->
      let rec first_nested i =
        if i < stop && not (Entry.is_nested entries.(i) ~depth)
        then first_nested (i + 1)
        else i
      in
      let nested = first_nested start in
      let plain : Ast.plain or_null =
        if nested = start
        then Null
        else (
          let { Entry.path; value; index = _ } = entries.(nested - 1) in
          match value with
          | Binding value -> This { value; loc = (Iarray.get path depth).loc }
          | Inherit _ -> assert false)
      in
      (match plain with
       | This { value; loc = _ } when nested = stop -> Value value
       | _ ->
         Nested
           { plain
           ; nested_loc = (Iarray.get entries.(nested).path depth).loc
           ; attrs = nested_layout ~pos:nested ~len:(stop - nested)
           })
  in
  let static =
    Iarray.init
      (Array.length group_starts - 1)
      ~f:(fun group ->
        let start = group_starts.(group) in
        let stop = group_starts.(group + 1) in
        { Ast.name = Entry.name entries.(start) ~depth |> Or_null.value_exn
        ; loc = first_defined ~start ~stop
        ; value = group_value ~start ~stop
        })
  in
  { static
  ; origin = Literal static
  ; inherit_sources
  ; dynamic =
      Iarray.init (stop - static_stop) ~f:(fun i ->
        let i = static_stop + i in
        let { Entry.path; value; index = _ } = entries.(i) in
        let attr = Iarray.get path depth in
        let value : Ast.binding_value =
          match value with
          | Inherit _ -> assert false
          | Binding e when not (Entry.is_nested entries.(i) ~depth) -> Value e
          | Binding _ ->
            Nested
              { plain = Null; nested_loc = attr.loc; attrs = nested_layout ~pos:i ~len:1 }
        in
        { Ast.attr; loc = path_loc entries.(i); value })
  }
;;

let expr ~toplevel e = expr (Toplevel toplevel) e
