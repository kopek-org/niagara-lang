type relevance_set = {
  endpoint : Variable.t;
  (* final receiving partner *)
  relevant_vars : Variable.Set.t;
  (* minimal set of variable needed to explain computation *)
}

type init_requirements = {
  mandatory_values : Variable.Set.t;
  (* necessities for resolution of events states *)
  initializable_values : Variable.Set.t;
  (* all useful cumulatives to have a coherent global state
     [mandatory_values] is strictly included in this set *)
}

type init_reason =
  | Advance of Literal.t

type init_valuation = {
  init_val : Literal.t;
  init_reason : init_reason;
}

type t = {
  var_info : VarInfo.collection;
  var_shapes : Context.shape Variable.Map.t;
  contexts : Context.world;
  compounds : Variable.Set.t Variable.Map.t;
  constants : Literal.t Variable.Map.t;
  init_valuations : init_valuation Variable.Map.t;
  relevance_sets : relevance_set Variable.Map.t;
  init_requirements : init_requirements;
  opposition_groups : Variable.Set.t StrMap.t;
  dep_graph : Variable.Graph.t;
}

let dummy_init_req =
{ mandatory_values = Variable.Set.empty;
  initializable_values = Variable.Set.empty;
}

let dummy = {
  var_info = Variable.Map.empty;
  var_shapes = Variable.Map.empty;
  contexts = Context.empty_world;
  compounds = Variable.Map.empty;
  constants = Variable.Map.empty;
  init_valuations = Variable.Map.empty;
  relevance_sets = Variable.Map.empty;
  init_requirements = dummy_init_req;
  opposition_groups = StrMap.empty;
  dep_graph = Variable.Graph.empty;
}

let print_variable infos fmt (v : Variable.t) =
  match VarInfo.get_name infos.var_info v with
  | Some name ->
    Format.fprintf fmt "%s/%d" name (Variable.uid v)
  | None ->
    VarInfo.print fmt (Variable.Map.find v infos.var_info)

let print_ctx_variable infos fmt ((v, proj) : Variable.t * Context.Group.t) =
  Format.fprintf fmt "@[<hv 2>%a@,%a@]" (print_variable infos) v
    (Context.print_projection infos.contexts) proj

let print_user_variable infos fmt (v : Variable.t) =
  match (Variable.Map.find v infos.var_info).origin with
    | Named name -> Format.pp_print_string fmt name
    | LabelOfPartner { partner; label } ->
      Format.fprintf fmt "%s[%s]"
        (VarInfo.get_any_name infos.var_info partner)
        label
    | ContextSpecialized { origin; context } ->
      let print_context fmt c =
        Format.fprintf fmt "%a"
          (Context.print_group_desc infos.contexts)
          (Context.group_desc infos.contexts c)
      in
      Format.fprintf fmt "%s(%a)"
        (VarInfo.get_any_name infos.var_info origin)
        print_context context
    | OppositionDelta { target; _ } ->
      Format.fprintf fmt "%s delta"
      (VarInfo.opposition_target_name infos.var_info target)
    | _ -> Format.pp_print_string fmt (VarInfo.get_any_name infos.var_info v)

let print_var_contexts infos fmt () =
  Variable.Map.iter (fun v shape ->
      Format.fprintf fmt "@[<hv 2>var %a@ %a@]@;"
        (print_ctx_variable infos) (v, Context.any_projection (infos.contexts))
        (Context.print_shape infos.contexts) shape
    )
    infos.var_shapes

let partners_of_opposition_target infos (target : VarInfo.OppositionTarget.t) =
  match target with
  | Partner p -> Variable.Set.singleton p
  | Group g ->
    match StrMap.find_opt g infos.opposition_groups with
    | None -> Variable.Set.empty
    | Some ps -> ps

let opposition_target_includes infos (target : VarInfo.OppositionTarget.t)
    (p : Variable.t) =
  Variable.Set.mem p (partners_of_opposition_target infos target)

