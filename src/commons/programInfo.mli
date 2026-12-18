type relevance_set = {
  endpoint : Variable.t;
  (* opposable variant of target *)
  relevant_vars : Variable.Set.t;
  (* minimal set of variable needed to explain opposable computation *)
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

val dummy : t

val print_variable : t -> Format.formatter -> Variable.t -> unit

val print_user_variable : t -> Format.formatter -> Variable.t -> unit

val print_ctx_variable : t -> Format.formatter -> Variable.t * Context.Group.t -> unit

val print_var_contexts : t -> Format.formatter -> unit -> unit

val partners_of_opposition_target : t -> VarInfo.OppositionTarget.t -> Variable.Set.t

val opposition_target_includes : t -> VarInfo.OppositionTarget.t -> Variable.t -> bool
