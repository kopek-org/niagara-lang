open Surface
open Dataflow
open Equ

type flow_view = AtInstant | Cumulated

type artefact_event =
  | Generic
  | PreviousState of Variable.t
  | RaiseTest of Variable.t

type result = {
  infos : ProgramInfo.t;
  aggr_eqs : Equ.aggregate_eqs;
  event_eqs : Equ.expr Variable.Map.t;
}

type opposed_expr = (expr * Variable.t option) Opposition.Target.Map.t

type expr_with_opps = expr * opposed_expr

module Acc = struct

type flat_op = {
  flat_expr : expr;
  flat_src : Variable.t;
  flat_cond : Condition.t;
  flat_event_path : VarInfo.event_loc list;
  flat_opposed : opposed_expr;
}

type comp_val = {
  cv_expr : expr;
  cv_cond : Condition.t;
  cv_opposed : opposed_expr;
}

type repartition_cluster = {
  shares : Repartition.part_or_def Repartition.t;
  enforce_fullness : bool;
  phantom_opposition : bool;
}

type backing_state = Backed | BackingRequired

type t = {
  pinfos : ProgramInfo.t;
  used_variables : Variable.Set.t;
  ctx_derivations : Variable.t Context.Group.Map.t Variable.Map.t;
  event_eqs : expr Variable.Map.t;
  repartitions : repartition_cluster Variable.Map.t; (* src key *)
  flat_eqs : flat_op list Variable.Map.t; (* dest key *)
  comp_val_eqs : comp_val list Variable.Map.t; (* dest key *)
  value_eqs : aggregate_eqs; (* dest key *)
  cumulation_vars : Variable.t Variable.Map.t;
  deficits_vars : (Variable.t * Condition.t) list Variable.Map.t;
  oppositions : Opposition.user_substitutions Opposition.Target.Map.t;
    (* target -> og variable -> subst expr *)
  opposition_providers : Variable.t Opposition.Target.Map.t; (* target -> provider *)
  phantom_dests : backing_state Variable.Map.t;
}

let make (pinfos : ProgramInfo.t) = {
  pinfos;
  used_variables = Variable.Set.empty;
  ctx_derivations = Variable.Map.empty;
  event_eqs = Variable.Map.empty;
  repartitions = Variable.Map.empty;
  flat_eqs = Variable.Map.empty;
  comp_val_eqs = Variable.Map.empty;
  value_eqs = Variable.Map.empty;
  cumulation_vars = Variable.Map.empty;
  deficits_vars = Variable.Map.empty;
  oppositions = Opposition.Target.Map.empty;
  opposition_providers = Opposition.Target.Map.empty;
  phantom_dests = Variable.Map.empty;
}

let find_vinfo t (v : Variable.t) =
  match Variable.Map.find_opt v t.pinfos.var_info with
  | None -> Report.raise_internal_error "Variable %d info not found" (Variable.uid v)
  | Some i -> i

let bind_vinfo t (v : Variable.t) (info : VarInfo.t) =
  { t with
    pinfos = {
      t.pinfos with
      var_info = Variable.Map.add v info t.pinfos.var_info
    }
  }

let create_var_from t ?(shadowing=false) (ov : Variable.t)
    (build : VarInfo.t -> VarInfo.t) =
  let set_shadowing i shadow =
    VarInfo.{ i with
      kind =
        match i.kind with
        | ParameterInput _ -> ParameterInput { shadow }
        | PoolInput _ -> PoolInput { shadow }
        | PoolIntermediate _ -> PoolIntermediate { shadow }
        | Computed _ -> Computed { shadow }
        | k -> k
    }
  in
  let v = Variable.create () in
  let oi = find_vinfo t ov in
  let oi =
    if shadowing then set_shadowing oi false else oi
  in
  let i = build oi in
  let t = bind_vinfo t v i in
  if shadowing then
    bind_vinfo t ov (set_shadowing oi true), v
  else
    t, v

let contexts t = t.pinfos.contexts

let is_actor t (v : Variable.t) =
  match Variable.Map.find_opt v t.pinfos.var_info with
  | None -> false
  | Some i -> VarInfo.is_partner i

let is_constant t (v : Variable.t) =
  let info = Variable.Map.find v t.pinfos.var_info in
  VarInfo.is_constant info

let create_cumulation t v =
  let t, cv =
    create_var_from t v (fun i ->
      { i with
        origin = Cumulative v;
        kind = match i.kind with
          | ParameterInput _ -> ParameterInput { shadow = true }
          | PoolInput _ -> PoolInput { shadow = true }
          | PoolIntermediate _ -> PoolIntermediate { shadow = true }
          | Computed _ -> Computed { shadow = true }
          | k -> k
      })
  in
  let cumulation_vars =
    Variable.Map.add v cv t.cumulation_vars
  in
  { t with cumulation_vars }, cv

let get_cumulation_var t (v : Variable.t) =
  match Variable.Map.find_opt v t.cumulation_vars with
  | Some v -> t, v
  | None ->
    match (Variable.Map.find v t.pinfos.var_info).kind with
    | Constant | Value { cumulative = true; _ } -> t, v
    | _ -> create_cumulation t v

let ensure_cumulation t (v : Variable.t) =
  fst @@ get_cumulation_var t v

let find_compound_vars t (v : Variable.t) =
  match Variable.Map.find_opt v t.pinfos.compounds with
  | None -> [v]
  | Some vs -> Variable.Set.elements vs

(** Explicit flagging of program objects to remove clutter generated in
    previous pass *)
let flag_variable_usage t (v : Variable.t) =
  { t with used_variables = Variable.Set.add v t.used_variables }

let var_shape t (v : Variable.t) =
  match Variable.Map.find_opt v t.pinfos.var_shapes with
  | Some shape -> shape
  | None -> Report.raise_error "No shape for var %d" (Variable.uid v)

let qualify_phantom t (v : Variable.t) =
  let var_info =
    Variable.Map.update v (function
        | None -> Report.raise_internal_error "Cannot qualify as phantom unknown variable"
        | Some i -> Some { i with VarInfo.phantom = true })
      t.pinfos.var_info
  in
  { t with
    pinfos = {
      t.pinfos with
      var_info
    }
  }

let register_opposition t ~(on : Variable.t) ~(target : Opposition.Target.t)
    ~(provider : Variable.t option) (subst : Opposition.user_substitution) =
  let oppositions =
    Opposition.Target.Map.update target (function
        | None -> Some (Variable.Map.singleton on subst)
        | Some opps -> Some (Variable.Map.add on subst opps))
      t.oppositions
  in
  let opposition_providers =
    Opposition.Target.Map.update target (function
        | None -> provider
        | Some p ->
          match provider with
          | Some provider when not @@ Variable.equal p provider ->
            Report.raise_multiple_opp_provider_error t.pinfos target
          | _ -> Some p)
      t.opposition_providers
  in
  let t = { t with oppositions; opposition_providers } in
  Option.fold ~none:t ~some:(ensure_cumulation t) provider

let register_event t (v : Variable.t) (e : expr) =
  { t with event_eqs = Variable.Map.add v e t.event_eqs }

let lift_event t (event, opp_evs : expr_with_opps)
    (kind : artefact_event) =
  let has_equal =
    match event with
    | EVar v -> Some v
    | _ ->
      Variable.Map.fold (fun v evt -> function
          | Some v -> Some v
          | None -> if event = evt then Some v else None)
        t.event_eqs None
  in
  let t, v =
    match has_equal with
    | Some evt -> t, evt
    | None ->
      let v = Variable.create () in
      let info = VarInfo.{
          origin =
            (match kind with
             | Generic -> AnonEvent
             | PreviousState v -> Peeking v
             | RaiseTest v -> RisingEvent v);
          typ = ValueType.TEvent;
          kind = Event;
          phantom = false;
        }
      in
      let t = bind_vinfo t v info in
      let t = flag_variable_usage t v in
      let t = register_event t v event in
      t, v
  in
  let t =
    Opposition.Target.Map.fold (fun target (expr, provider) t ->
        register_opposition t ~on:v ~target ~provider
          (Opposition.Substitute
          { expr; kind = Other; condition = Condition.always }))
      opp_evs t
  in
  t, v

let mark_source_as_base t (src : Variable.t) =
  let repartitions =
    Variable.Map.update src (function
        | None -> Some {
            shares = [];
            enforce_fullness = false;
            phantom_opposition = true
          }
        | Some r -> Some {
            r with
            enforce_fullness = false;
            phantom_opposition = true
          })
      t.repartitions
  in
  { t with repartitions }

let register_part t ~(act : Condition.t) ~(src : Variable.t)
    ~(dest : Variable.t) ~(event_path : VarInfo.event_loc list)
    (part : Repartition.part_or_def) =
  let share = Repartition.{ dest; part; condition = act; event_path } in
  let repartitions =
    Variable.Map.update src (function
        | None -> Some {
            shares = [ share ];
            enforce_fullness = true;
            phantom_opposition = false;
          }
        | Some rs -> Some { rs with shares = share::rs.shares })
      t.repartitions
  in
  { t with repartitions }

let register_redist t ~(act : Condition.t) ~(src : Variable.t)
    ~(dest : Variable.t) ~(non_opp : bool)
    (part : R.t) (opps : (Opposition.Target.t * R.t * Variable.t) list) =
  let opps =
    List.map (fun (opp_target, opp_value, opp_provider) ->
      Repartition.{ opp_target; opp_value; opp_provider }) opps
  in
  let kind = if non_opp then Repartition.NonOpposable else Opposable in
  register_part t ~act ~src ~dest (Part { part = part, opps; kind })

let register_default t ~(act : Condition.t) ~(src : Variable.t)
    ~(dest : Variable.t) =
  register_part t ~act ~src ~dest Default

let register_deficit t ~(act : Condition.t) ~(provider : Variable.t)
    ~(pool : Variable.t) =
  register_part t ~act ~src:pool ~dest:provider Deficit

let register_flat t
    ~(act : Condition.t) ~(src : Variable.t)
    ~(dest : Variable.t) ~(event_path : VarInfo.event_loc list)
    (expr, opps : expr_with_opps) =
  let flat = {
    flat_src = src;
    flat_expr = expr;
    flat_cond = act;
    flat_event_path = event_path;
    flat_opposed = opps;
  }
  in
  let flat_eqs =
    Variable.Map.update dest (function
        | None -> Some [ flat ]
        | Some rs -> Some (flat::rs))
      t.flat_eqs
  in
  { t with flat_eqs; }

let register_comp_val t
    ~(act : Condition.t) ~(dest : Variable.t) (expr, opps : expr_with_opps) =
  let cv = {
    cv_expr = expr;
    cv_cond = act;
    cv_opposed = opps;
  }
  in
  let comp_val_eqs =
    Variable.Map.update dest (function
        | None -> Some [ cv ]
        | Some rs -> Some (cv::rs))
      t.comp_val_eqs
  in
  { t with comp_val_eqs; }

let register_aggregation t ~(act : Condition.t) ~(dest : Variable.t) (v : Variable.t) =
  let value_eqs =
    Variable.Map.update dest (function
        | None -> Some (More [v, act])
        | Some (More vars) -> Some (More ((v, act)::vars))
        | Some (One _) ->
          Report.raise_internal_error "Cannot aggregate on valuation expression")
      t.value_eqs
  in
  { t with value_eqs }

let register_value t ~(act : Condition.t) ~(dest : Variable.t) (expr : expr) =
  let ge = { eq_act = act; eq_expr = expr } in
  let value_eqs =
    Variable.Map.update dest (function
        | None -> Some (One ge)
        | Some _ ->
          Report.raise_internal_error "Cannot register valuation on aggregation")
      t.value_eqs
  in
  { t with value_eqs; }

let request_dest_backing t (dest : Variable.t) =
  { t with
    phantom_dests =
      Variable.Map.update dest
        (function None -> Some BackingRequired | x -> x)
        t.phantom_dests
  }

let register_dest_backing t (dest : Variable.t) =
  let t = qualify_phantom t dest in
  { t with
    phantom_dests =
      Variable.Map.update dest (function
          | None | Some BackingRequired -> Some Backed
          | Some Backed ->
            Report.raise_multiple_backing_error t.pinfos dest)
        t.phantom_dests
  }

let register_advance t (advanced_cumul : Variable.t) (amount : Literal.t) =
  let offset =
    match amount with
    | Literal.LInteger i -> Literal.LInteger (Z.neg i)
    | LRational r -> LRational (R.neg r)
    | LMoney m -> LMoney (R.neg m)
    | LDate _ | LDuration _ -> assert false
  in
  { t with
    pinfos = {
      t.pinfos with
      init_valuations =
        Variable.Map.add advanced_cumul
          ProgramInfo.{
            init_val = offset;
            init_reason = Advance amount;
          }
          t.pinfos.init_valuations;
    }
  }

let add_deficit_var t ~(act : Condition.t) ~(provider : Variable.t) (def : Variable.t) =
  { t with
    deficits_vars =
      Variable.Map.update provider (function
          | None -> Some [def,act]
          | Some vs -> Some ((def, act)::vs))
        t.deficits_vars
  }

let find_derivation_opt t (v : Variable.t) (ctx : Context.Group.t) =
  match Variable.Map.find_opt v t.ctx_derivations with
  | None -> None
  | Some cgm ->
    Context.Group.Map.find_opt ctx cgm

(* Fetch for the one variable to this exact context group *)
let get_derivative_var t (v : Variable.t) (ctx : Context.Group.t) =
  match find_derivation_opt t v ctx with
  | Some v -> t, v
  | None ->
    match Variable.Map.find_opt v t.pinfos.var_shapes with
    | None -> ensure_cumulation t v, v
    | Some s ->
      if Context.is_whole_shape t.pinfos.contexts s
      then ensure_cumulation t v, v else
        (* Fragile: Generating new variable for the given group without checking
           whever there is already one whose group overlap. This should not be an
           issue as the analysis should not produce such cases, but vulnerable
           nonetheless. *)
        let t, dv =
          create_var_from ~shadowing:true t v
            (fun i -> { i with origin = ContextSpecialized { origin = v; context = ctx } })
        in
        let t = flag_variable_usage t dv in
        let t = ensure_cumulation t dv in
        let t = {
          t with
          pinfos = {
            t.pinfos with
            var_shapes = Variable.Map.add dv
                (Context.shape_of_groups [ctx]) t.pinfos.var_shapes;
          };
          ctx_derivations =
            Variable.Map.update v (function
                | None -> Some (Context.Group.Map.singleton ctx dv)
                | Some groups -> Some (Context.Group.Map.add ctx dv groups)
              )
              t.ctx_derivations;
        }
        in
        t, dv

(** When fetching variables in a specific context, we need the groups to
      either be completely included in the given context, to simply overlap with
      it, depending on the intended use of the variables. *)
type derivation_mode = Strict | Inclusive

(* Actors do not have context distinctions, but have labels. This type makes
   clear what is found when requesting variables through abstract reference. *)
type compound_derivation =
  | ActorComp of { base : Variable.t; compound : Variable.t list }
  | ContextVar of Variable.t list

(* Fetch all variables included (according to the given mode) in the given
   context *)
let derive_ctx_variables ~mode t (v : Variable.t) (ctx : Context.Group.t) =
  if is_actor t v then
    let compound = find_compound_vars t v in
    let t =
      List.fold_left (fun t v ->
          flag_variable_usage (ensure_cumulation t v) v)
        t compound
    in
    t, ActorComp { base = v; compound; }
  else if is_constant t v then
    t, ContextVar [v]
  else
    let shape = var_shape t v in
    let subshape =
      match mode with
      | Strict -> Context.shape_filter_projection shape ctx
      | Inclusive -> Context.shape_overlap_subshape shape ctx
    in
    let t, vars =
      Context.shape_fold (fun (t, vars) group ->
          let t, v = get_derivative_var t v group in
          t, v::vars)
        (t, []) subshape
    in
    t, ContextVar vars

let group_productions ~produce ~aggr_var t ops =
  let t, pvars = produce t ops in
  match pvars with
  | [v] -> t, v
  | _ ->
    let t, agv = aggr_var t in
    let t, cond =
      List.fold_left (fun (t, cond) (v, act) ->
          register_aggregation t ~act ~dest:agv v,
          Condition.disj cond act
        )
        (t, Condition.never) pvars
    in
    t, (agv, cond)

let convert_repartitions t =
  let register_part t src ({condition; part; dest; event_path }
                           : Repartition.opposable_part Repartition.share) =
    let part, opposed = part in
    let t, ov = create_var_from t dest (fun i ->
        { i with
          kind = Intermediary;
          origin = OperationDetail
              { op_kind = Quotepart part;
                source = src;
                target = dest;
                condition = event_path
              }
        })
    in
    let t =
      List.fold_left (fun t Repartition.{ opp_value; opp_target; opp_provider } ->
          let kind =
            Opposition.QuotePart { source = src; delta = R.(opp_value - part) }
          in
          let expr = EMult (EConst (LRational opp_value), EVar src) in
          let subst = Opposition.Substitute { expr; kind; condition } in
          register_opposition t ~on:ov ~target:opp_target
            ~provider:(Some opp_provider) subst)
        t opposed
    in
    let expr = EMult (EConst (LRational part), EVar src) in
    let t = register_value t ~act:condition ~dest:ov expr in
    t, (ov, condition)
  in
  let conv_deficit t src stage_var
      (def_share : Repartition.unified_parts Repartition.share option)
      (non_opp_shares : Repartition.non_opposable_part Repartition.t)  =
    let expr = ENeg (EVar stage_var) in
    let t, expr =
      List.fold_left (fun (t, expr) nop_share ->
          let Repartition.{ nop_part; nop_provisioned } =
            nop_share.Repartition.part
          in
          let t, (v, act) =
            register_part t src
              { nop_share with part = (nop_part, []) }
          in
          let t = qualify_phantom t v in
          let t = register_aggregation t ~act ~dest:nop_share.dest v in
          let expr =
            if nop_provisioned
            (* provisioned QPs don't fall into deficit *)
            then expr
            else EAdd (expr, EVar v)
          in
          t, expr)
        (t, expr) non_opp_shares
    in
    match def_share with
    | None -> t
    | Some {dest; condition; part; event_path } ->
      let t, ov = create_var_from t dest (fun i ->
          { i with
            kind = Intermediary;
            origin = OperationDetail {
                condition = event_path;
                op_kind = Deficit part;
                source = dest;
                target = src }
          })
      in
      let t = register_value t ~act:condition ~dest:ov expr in
      add_deficit_var t ~act:condition ~provider:dest ov
  in
  let stage_reps t src stage_var stage directs defaults =
    (* Staging of repartition to create dependencies between them
       even when completely time-separated.

       The stages are computed with [Condition.time_staging] which
       orders shares conditions (sliced, when necessary) by timing.
       Default computation ensures that they are mutually exclusives,
       and so a single stage can match several defaults without
       risking them coexisting. And the stages themselves are also
       exclusives.

       The general idea here is to have the default repartitions of
       a stage being substracted from the diff value they use, and
       use that as the diff for the next stage. Such diffs would
       always equal zero by definition, but the trick is that the
       default repartitions that exists only in their conditions,
       exclusives from those of the next stage. Thus, all diffs in
       their respective stage condition are equal to the value of
       the source pool minus the direct repartitions. *)
    let get_staged_rep_var t stage share_cond rep_var =
      let one_rep = Condition.(is_never @@ excluded share_cond stage) in
      if one_rep then t, rep_var else
        let act = Condition.conj share_cond stage in
        let t, staged_rep =
          create_var_from t rep_var (fun i ->
              { i with
                origin = StagedRepartition { rep = rep_var; stage }
              })
        in
        let t = register_aggregation t ~act ~dest:rep_var staged_rep in
        t, staged_rep
    in
    let rem_directs, direct_vars =
      List.partition (fun (_, dc) ->
          Condition.(is_never @@ conj stage dc))
        directs
    in
    let t, def_vars =
      (* For each stage we need to go through every default shares,
         because some of them might have non-monotonous conditions
         that make them appears in several layer, and end up having
         several equations, one for each subset of conditions. *)
      let def_expr =
        List.fold_left (fun e (dv, _) -> EAdd (e, ENeg (EVar dv)))
          (EVar stage_var)
          direct_vars
      in
      List.fold_left
        (fun (t, rv)
          (rep_var, (share : Repartition.unified_parts Repartition.share)) ->
          let act = Condition.conj share.condition stage in
          if Condition.is_never act then t, rv else
            let t, staged_rep = get_staged_rep_var t stage share.condition rep_var in
            let t = register_value t ~act ~dest:staged_rep def_expr in
            t, staged_rep::rv)
        (t, []) defaults
    in
    let stage_expr =
      List.fold_left (fun e rv ->
          EAdd (e, ENeg (EVar rv)))
        (EVar stage_var)
        ((List.map fst direct_vars) @ def_vars)
    in
    let t, stage_var =
      create_var_from t src (fun i ->
          { i with
            kind = Intermediary;
            origin = PoolStage src;
          })
    in
    let t = register_value t ~act:Condition.always ~dest:stage_var stage_expr in
    t, stage_var, rem_directs
  in
  Variable.Map.fold (fun src { shares = reps; enforce_fullness; phantom_opposition } t ->
      let reps =
        (* resolve phantom dests *)
        let open Repartition in
        List.map (fun rep ->
            match rep.part with
            | Default | Deficit -> rep
            | Part { part; kind = _ } ->
              if Variable.Map.mem rep.dest t.phantom_dests && not phantom_opposition
              then { rep with part = Part { part; kind = Phantom }}
              else rep)
          reps
      in
      let fullrep =
        match Repartition.resolve_fullness ~enforce_fullness reps with
        | Ok fr -> fr
        | Error (ImperfectSum p) ->
          Report.raise_repartition_error t.pinfos src p
        | Error (MultipleDefRep) ->
          Report.raise_multiple_def_rep_error t.pinfos src
      in
      let stages =
        let stage_generation = true in
        if stage_generation then
          Condition.time_ranking @@
          List.map (fun sh -> sh.Repartition.condition) fullrep.parts
          @ List.map (fun sh -> sh.Repartition.condition) fullrep.defaults
        else [ Condition.always ]
      in
      let t, directs =
        List.fold_left_map
          (fun t (share : Repartition.opposable_part Repartition.share) ->
             let t, (ov, act) =
               register_part t src { share with condition = share.condition } in
             let t = register_aggregation t ~act:share.condition ~dest:share.dest ov in
             t, (ov, act))
          t fullrep.parts
      in
      let t, default_reps =
        List.fold_left_map (fun t (share : _ Repartition.share) ->
            let t, ov = create_var_from t share.dest (fun i ->
                { i with
                  kind = Intermediary;
                  origin = OperationDetail
                      { op_kind = Default share.part;
                        source = src;
                        target = share.dest;
                        condition = share.event_path
                      }
                })
            in
            let t = register_aggregation t ~act:share.condition ~dest:share.dest ov in
            t, (ov, share))
          t fullrep.defaults
      in
      let t, last_stage_var, _ =
        List.fold_left (fun (t, stage_var, directs) stage ->
            stage_reps t src stage_var stage directs default_reps)
          (t, src, directs)
          stages
      in
      conv_deficit t src last_stage_var fullrep.deficits fullrep.non_opp_parts)
    t.repartitions t

let convert_flats t =
  let vars_of_expr e =
    let vs = vars_of_expr e in
    Variable.Set.filter (fun v ->
        (Variable.Map.find v t.pinfos.var_info).kind <> Constant)
      vs
  in
  let produce_op dest src t flat =
    let origin : VarInfo.origin =
      OperationDetail {
        condition = flat.flat_event_path;
        op_kind = Bonus (vars_of_expr flat.flat_expr);
        source = src;
        target = dest
      }
    in
    let t, ldest =
      create_var_from t dest (fun i ->
          { i with
            origin;
            kind = Intermediary
          })
    in
    let t = register_value t ~act:flat.flat_cond ~dest:ldest flat.flat_expr in
    let t = register_aggregation t ~act:flat.flat_cond ~dest:src ldest in
    let t =
      Opposition.Target.Map.fold (fun target (expr, provider) t ->
          let kind = Opposition.Flat { source = src } in
          let subst = Opposition.Substitute { expr; kind; condition = flat.flat_cond } in
          register_opposition t ~on:ldest ~target ~provider subst)
        flat.flat_opposed t
    in
    t, (ldest, flat.flat_cond)
  in
  Variable.Map.fold (fun dest flats t ->
      let grouped_flats =
        List.fold_left (fun gs flat ->
            Variable.Map.update flat.flat_src (function
                | None -> Some [flat]
                | Some fs -> Some (flat::fs))
              gs)
          Variable.Map.empty flats
      in
      Variable.Map.fold (fun src flats t ->
          let t, (pvar, pcond) =
            group_productions
              ~produce:(List.fold_left_map (produce_op dest src))
              ~aggr_var:(fun t -> create_var_from t dest (fun i ->
                  { i with
                    kind = Intermediary;
                    origin = OperationSum { source = src; target = dest }
                  }))
              t flats
          in
          register_aggregation t ~act:pcond ~dest pvar)
        grouped_flats t)
    t.flat_eqs t

let convert_comp_val t =
  let vars_of_expr e =
    let vs = vars_of_expr e in
    Variable.Set.filter (fun v ->
        (Variable.Map.find v t.pinfos.var_info).kind <> Constant)
      vs
  in
  let produce_local dest t cv =
    let t, ldest =
      create_var_from t dest (fun i ->
          { i with
            origin = LocalValuation {
                target = dest;
                deps = vars_of_expr cv.cv_expr
              };
            kind = Intermediary;
          })
    in
    let t = register_value t ~act:cv.cv_cond ~dest:ldest cv.cv_expr in
    let t =
      Opposition.Target.Map.fold (fun target (expr, provider) t ->
          register_opposition t ~on:ldest ~target ~provider
            (Opposition.Substitute
               { expr; condition = cv.cv_cond; kind = Other }))
        cv.cv_opposed t
    in
    register_aggregation t ~act:cv.cv_cond ~dest ldest
  in
  Variable.Map.fold (fun dest cvs t ->
      List.fold_left (produce_local dest) t cvs)
    t.comp_val_eqs t

let aggregate_derivations t =
  Variable.Map.fold (fun dest ctxv t ->
      let t = ensure_cumulation t dest in
      Context.Group.Map.fold (fun _ctx deriv t ->
          register_aggregation t ~act:Condition.always ~dest deriv)
        ctxv t)
    t.ctx_derivations t

let aggregate_compounds t =
  Variable.Map.fold (fun dest ctxv t ->
      let t = ensure_cumulation t dest in
      Variable.Set.fold (fun c t ->
          if Variable.equal dest c then t else
            register_aggregation t ~act:Condition.always ~dest c)
        ctxv t)
    t.pinfos.compounds t

let convert_cumulations t =
  Variable.Map.fold (fun instant cumul t ->
      let expr = EAdd (EPre cumul, EVar instant) in
      register_value t ~act:Condition.always ~dest:cumul expr)
    t.cumulation_vars t

let convert_deficits t =
  Variable.Map.fold (fun provider dvars t ->
      let t, (sumdef, act) =
        match dvars with
      | [v] -> t, v
      | _ ->
        group_productions
          ~produce:(fun t defs -> t, defs)
          ~aggr_var:(fun t ->
              create_var_from t provider (fun i ->
              { i with
                kind = Intermediary;
                origin = DeficitSum provider
              }))
          t dvars
      in
      register_aggregation t ~act ~dest:provider sumdef)
    t.deficits_vars t

let resolve_oppositions (t : t) =
  let Opposition.{ opp_var_info; opp_value_eqs; opp_event_eqs; opp_relevance_sets } =
    Opposition.resolve t.pinfos t.value_eqs t.event_eqs
      t.oppositions ~cumulatives:t.cumulation_vars ~providers:t.opposition_providers
  in
  { t with
    pinfos =
      { t.pinfos with
        var_info = opp_var_info;
        relevance_sets = opp_relevance_sets
      };
    value_eqs = opp_value_eqs;
    event_eqs = opp_event_eqs;
  }

let convert_constants t =
  let value_eqs =
    Variable.Map.fold (fun c l vals ->
        let eq = {
          eq_act = Condition.always;
          eq_expr = EConst l;
        }
        in
        Variable.Map.add c (One eq) vals)
      t.pinfos.constants t.value_eqs
  in
  { t with value_eqs }

let build_init_requirements t =
  let open ProgramInfo in
  let add_event_reqs v reqs =
    match Variable.Map.find_opt v t.event_eqs with
    | None -> reqs
    | Some expr ->
      { reqs with
        mandatory_values =
          Variable.Set.union
            (vars_of_expr expr)
            reqs.mandatory_values
      }
  in
  let add_cumulative_reqs v reqs =
    { reqs with
      initializable_values =
        Variable.Set.add v reqs.initializable_values
    }
  in
  let add_init_vs init_vs =
    let rec aux ivs v =
      if Variable.Set.mem v init_vs
      then Variable.Set.add v ivs
      else
        match Variable.Map.find v t.value_eqs with
        | One { eq_expr; _ } ->
          Variable.Set.fold (fun v ivs -> aux ivs v)
            (vars_of_expr eq_expr)
            ivs
        | More vl ->
          List.fold_left
            (fun ivs (v,_) -> aux ivs v)
            ivs vl
    in
    aux
  in
  let initable v =
    match (Variable.Map.find v t.pinfos.var_info).origin with
    | Named _ | Cumulative _ | OpposingVariant _ | LabelOfPartner _
    | ContextSpecialized _ | TemporalConstraint _ -> true
    | _ -> false
  in
  let raw_initr =
    Variable.Map.fold (fun v info reqs ->
        match info.VarInfo.kind with
        | Event ->
          (match info.origin with
            | Named _ | AnonEvent
            | OpposingVariant { variant = (Named _ | AnonEvent); _ } ->
              add_event_reqs v reqs
            | _ -> reqs)
        | _ ->
          match info.origin with
          | Cumulative origin
          | OpposingVariant { variant = (Cumulative _); origin; _ } ->
            if initable origin then
              add_cumulative_reqs v reqs
            else reqs
          | _ -> reqs)
      t.pinfos.var_info
      t.pinfos.init_requirements
  in
  let mandatory_values =
    let add_init_vs = add_init_vs raw_initr.initializable_values in
    Variable.Set.fold (fun v mv -> add_init_vs mv v)
      raw_initr.mandatory_values
      Variable.Set.empty
  in
  let init_requirements =
    { raw_initr with mandatory_values }
  in
  let cumul_to_flow v =
    match (Variable.Map.find v t.pinfos.var_info).origin with
    | Cumulative v'
    | OpposingVariant { variant = Cumulative v'; _ }
      -> v'
    | _ -> v
  in
  let init_requirements =
    { mandatory_values =
        Variable.Set.map cumul_to_flow init_requirements.mandatory_values;
      initializable_values =
        Variable.Set.map cumul_to_flow init_requirements.initializable_values;
    }
  in
  { t with
    pinfos =
      { t.pinfos with init_requirements }
  }

let check_backing_requirement t =
  Variable.Map.iter (fun dest backing_state ->
      match backing_state with
      | Backed -> ()
      | BackingRequired ->
        Report.raise_missing_backing_error t.pinfos dest)
    t.phantom_dests

let check_pool_completeness t =
  let check_distribution v =
    if not (Variable.Map.mem v t.repartitions) then
      Report.raise_repartition_error t.pinfos v R.zero
  in
  Variable.Map.iter (fun v vinfo ->
      if VarInfo.classify vinfo = Flow then
      match vinfo.VarInfo.kind with
        | PoolInput { shadow = false } ->
          check_distribution v
        | PoolIntermediate { shadow = false }
        | Computed { shadow = false } ->
          check_distribution v
        | _ -> ())
    t.pinfos.var_info

let produce_aggregated_eqs t =
  let _missing_backing_error = check_backing_requirement t in
  let t = convert_constants t in
  let () = check_pool_completeness t in
  let t = convert_repartitions t in
  let t = convert_flats t in
  let t = convert_comp_val t in
  let t = aggregate_derivations t in
  let t = aggregate_compounds t in
  let t = convert_cumulations t in
  let t = convert_deficits t in
  let t = resolve_oppositions t in
  let t = build_init_requirements t in
  { infos = t.pinfos;
    aggr_eqs = t.value_eqs;
    event_eqs = t.event_eqs;
  }

end

let shape_of_ctx_var acc (v : Ast.contextualized_variable) =
  let v, proj = v in
  let vshape = Acc.var_shape acc v in
  Context.shape_filter_projection vshape proj

let resolve_projection_context ~context ~refinement =
  (* Apply further coercion through the refinement. We cannot allow
     the user to break context inference *)
  Context.Group.inter context refinement

(* Used only to compute constant quoteparts *)
let rec reduce_to_r (e : expr) : R.t option =
  let to_rational = function
    | Literal.LInteger f -> Some R.(~$$f)
    | LRational f -> Some f
    | _ -> None
  in
  let r_of_binop op e1 e2 =
    let e1 = reduce_to_r e1 in
    let e2 = reduce_to_r e2 in
    match e1, e2 with
    | Some e1, Some e2 -> Some (op e1 e2)
    | _ -> None
  in
  match e with
  | EConst l -> to_rational l
  | EVar _ | EPre _ | EMerge _ | ENot _ | EAnd _ | EGe _ -> None
  | EAdd (e1, e2) -> r_of_binop R.add e1 e2
  | EMult (e1, e2) -> r_of_binop R.mul e1 e2
  | ENeg e -> Option.map R.neg (reduce_to_r e)
  | EInv e -> Option.map R.inv (reduce_to_r e)

let var_view acc (view : flow_view) (v : Variable.t) =
  match view with
  | AtInstant -> acc, v
  | Cumulated -> Acc.get_cumulation_var acc v

(* When refering a named variable, it may actually refers to several variables
   according to the context. In this case, it refers to their sum. *)
let aggregate_vars acc ~view (vars : Variable.t list) =
  match vars with
  | [] -> Report.raise_internal_error "Should have found derivative vars"
  | v::vs ->
    let acc, v = var_view acc view v in
    List.fold_left (fun (acc, e) v ->
        let acc, v = var_view acc view v in
        acc, EAdd (e, EVar v))
      (acc, EVar v) vs

let translate_binop (op : Ast.binop) (e1 : expr) (e2 : expr) =
  match op with
  | Add -> EAdd (e1, e2)
  | Sub -> EAdd (e1, ENeg e2)
  | Mult -> EMult (e1, e2)
  | Div -> EMult (e1, EInv e2)

let combine_fopps acc (cmb : expr -> expr -> expr)
    (canon1, opps1 : expr_with_opps) (canon2, opps2 : expr_with_opps) =
  cmb canon1 canon2,
  Opposition.Target.Map.merge (fun tgt o1 o2 ->
      let e1, e2, p =
        match o1, o2 with
        | None, None -> assert false
        | Some (e1, p1), None -> e1, canon2, p1
        | None, Some (e2, p2) -> canon1, e2, p2
        | Some (e1, p1), Some (e2, p2) ->
          match p1, p2 with
          | Some p1, Some p2 ->
            if not @@ Variable.equal p1 p2 then
              Report.raise_multiple_opp_provider_error acc.Acc.pinfos tgt
            else
              e1, e2, Some p1
          | None, p | p, None -> e1, e2, p
      in
      Some (cmb e1 e2, p))
    opps1 opps2

let rec register_constrained_eq acc
    (typ : ValueType.t) (f, opps : expr_with_opps) (constr : Ast.contextualized Ast.event_constr) =
  let dest = Variable.create () in
  let acc, act, event_loc =
    match constr with
    | Before e ->
      let acc, eexpr = translate_event acc e in
      let acc, e = Acc.lift_event acc eexpr Generic in
      acc, Condition.of_event e false, VarInfo.Before e
    | After e ->
      let acc, eexpr = translate_event acc e in
      let acc, e = Acc.lift_event acc eexpr Generic in
      acc, Condition.of_event e true, VarInfo.After e
  in
  let acc = Acc.bind_vinfo acc dest
      (VarInfo.{
          typ;
          origin = TemporalConstraint event_loc;
          kind = Intermediary;
          phantom = false })
  in
  let acc = Acc.register_value acc ~act ~dest f in
  let acc =
    Opposition.Target.Map.fold (fun target (expr, provider) acc ->
        Acc.register_opposition acc ~on:dest ~target ~provider
          (Opposition.Substitute
             { expr; condition = Condition.always; kind = Other }))
      opps acc
  in
  acc, dest

and translate_formula acc ~(ctx : Context.Group.t) ~(view : flow_view)
    (f : Ast.contextualized Ast.formula) =
  match f.formula_desc with
  | Literal l -> acc, (EConst l, Opposition.Target.Map.empty)
  | Variable (v, proj) ->
    let proj = resolve_projection_context ~context:ctx ~refinement:proj in
    let acc, vs = Acc.derive_ctx_variables ~mode:Strict acc v proj in
    let vs = match vs with
      | ActorComp c -> [c.base]
      | ContextVar vs -> vs
    in
    let acc, f = aggregate_vars acc ~view vs in
    acc, (f, Opposition.Target.Map.empty)
  | Binop (op, f1, f2) ->
    let acc, e1 = translate_formula ~ctx acc ~view f1 in
    let acc, e2 = translate_formula ~ctx acc ~view f2 in
    acc, (combine_fopps acc (translate_binop op) e1 e2)
  | Total f -> translate_formula ~ctx acc ~view:Cumulated f
  | Instant f -> translate_formula ~ctx acc ~view:AtInstant f
  | Opposed (f, VarOpp { opp_towards; opp_value; opp_provider }) ->
    let acc, (fc, fopps) = translate_formula ~ctx acc ~view f in
    let acc, (fo, oops) = translate_formula ~ctx acc ~view opp_value in
    if not @@ Opposition.Target.Map.is_empty oops
       || Opposition.Target.Map.mem opp_towards fopps
    then
      Report.raise_error "forbidden nested opposable formulae";
    let fopps = Opposition.Target.Map.add opp_towards (fo, Some opp_provider) fopps in
    acc, (fc, fopps)
  | TypedConstraint { formula; typ; is_linear; temporal_constr } ->
    let sub_view = if is_linear then AtInstant else view in
    let acc, f = translate_formula ~ctx acc ~view:sub_view formula in
    let acc, v = register_constrained_eq acc typ f temporal_constr in
    let acc, v = var_view acc view v in
    acc, (EVar v, Opposition.Target.Map.empty)

and translate_event acc (eexpr : Ast.contextualized Ast.event_expr) =
  match eexpr.event_expr_desc with
  | EventVar v -> acc, (EVar v, Opposition.Target.Map.empty)
  | EventComp (Eq, f1, f2) ->
    let ctx = Context.any_projection (Acc.contexts acc) in
    let acc, e1 = translate_formula ~ctx ~view:Cumulated acc f1 in
    let acc, e2 = translate_formula ~ctx ~view:Cumulated acc f2 in
    let e = combine_fopps acc (fun e1 e2 -> EGe (e1, e2)) e1 e2 in
    acc, e
  | EventConj (e1, e2) ->
    let acc, e1 = translate_event acc e1 in
    let acc, e2 = translate_event acc e2 in
    let e = combine_fopps acc (fun e1 e2 -> EAnd (e1, e2)) e1 e2 in
    acc, e
  | EventDisj _ -> assert false

let translate_redistribution acc ~(ctx : Context.Group.t)
    ~(act : Condition.t)
    ~(src : Variable.t) ~(dest : Ast.contextualized_variable)
    (redist : Ast.contextualized Ast.redistribution) =
  let proj = resolve_projection_context ~context:ctx ~refinement:(snd dest) in
  let acc, dest = Acc.derive_ctx_variables ~mode:Inclusive acc (fst dest) proj in
  let dest =
    match dest with
    | ActorComp c -> c.base
    | ContextVar [v] -> v
    | _ -> Report.raise_internal_error "Destination context inapplicable"
  in
  match redist.redistribution_desc with
  | Part (f, non_opp) ->
    let acc, (partf, fopps) = translate_formula ~ctx ~view:AtInstant acc f in
    let part =
      match reduce_to_r partf with
      | Some p -> p
      | None -> Report.raise_error "Non-constant quotepart"
    in
    (* TODO: probably shouldn't allow opposition on "non-opposable" QP *)
    let opps =
      Opposition.Target.Map.fold (fun target (value, provider) opps ->
          let opp_part =
            match reduce_to_r value with
            | Some p -> p
            | None -> Report.raise_error "Non-constant quotepart"
          in
          let provider =
            match provider with
            | None ->
              Report.raise_internal_error "missing provider on quotepart opposition"
            | Some p -> p
          in
          (target, opp_part, provider)::opps)
        fopps []
    in
    Acc.register_redist acc ~act ~src ~dest ~non_opp part opps
  | Flat f ->
    let acc, e = translate_formula ~ctx ~view:AtInstant acc f in
    Acc.register_flat acc ~act ~src ~dest e
  | Default -> Acc.register_default acc ~act ~src ~dest

let translate_redist_w_dest acc
    ~(ctx : Context.Group.t) ~(act : Condition.t)
    ~(src : Variable.t) ~(dest_must_be_backed : bool)
    ~(def_dest : Ast.contextualized_variable option)
    (WithVar (redist, dest) : Ast.contextualized Ast.redistrib_with_dest)
  =
  let dest =
    match def_dest, dest with
    | Some _, Some dest (* TODO warning *)
    | None, Some dest -> dest
    | Some default, None -> default
    | None, None -> Report.raise_missing_dest_error ()
  in
  let acc =
    if dest_must_be_backed then
      Acc.request_dest_backing acc (fst dest)
    else acc
  in
  translate_redistribution ~ctx ~act ~src ~dest acc redist

let translate_condition acc (cond : Ast.contextualized Ast.event_expr) =
  let acc, eexpr = translate_event acc cond in
  Acc.lift_event acc eexpr Generic

let event_trigger acc (base_evt : Variable.t) =
  let acc, prev_evt =
    Acc.lift_event acc
      (EPre base_evt, Opposition.Target.Map.empty) (PreviousState base_evt)
  in
  Acc.lift_event acc
    (EAnd (ENot (EVar prev_evt), EVar base_evt), Opposition.Target.Map.empty)
    (RaiseTest base_evt)

let conds_of_event ~act (evt : Variable.t) =
  let condt = Condition.(conj (of_event evt true) act) in
  let condf = Condition.(conj (of_event evt false) act) in
  condt, condf

let translate_redists acc
    ~(ctx : Context.Group.t)
    ~(act : Condition.t) ~(src : Variable.t)
    ~(dest_must_be_backed : bool)
    ~(def_dest : Ast.contextualized_variable option)
    ~(event_path : VarInfo.event_loc list)
    (rs : Ast.contextualized Ast.redistrib_with_dest list) =
  List.fold_left
    (translate_redist_w_dest ~ctx ~act ~src
       ~dest_must_be_backed ~def_dest ~event_path)
    acc rs

let rec translate_guarded_obj : type obj. Acc.t
  -> (Acc.t -> ctx:Context.Group.t
      -> act:Condition.t -> event_path:VarInfo.event_loc list -> obj -> Acc.t)
  -> ctx:Context.Group.t -> act:Condition.t -> event_path:VarInfo.event_loc list
  -> (Ast.contextualized, obj) Ast.guarded_redistrib
  -> Acc.t =
 fun acc obj_process ~ctx ~act ~event_path go ->
  let merge_event e = e::event_path in
  match go with
  | Atom a -> obj_process acc ~ctx ~act ~event_path a
  | Whens gs ->
    List.fold_left (fun acc (cond, go) ->
        let acc, trigger = translate_condition acc cond in
        let acc, evt = event_trigger acc trigger in
        let condt, _ = conds_of_event ~act evt in
        translate_guarded_obj acc obj_process
          ~ctx ~act:condt ~event_path:(merge_event (When trigger)) go)
      acc gs
  | Branches { befores; afters } ->
    let acc, act =
      List.fold_right (fun (cond, go) (acc, act) ->
          let acc, evt = translate_condition acc cond in
          let condt, condf = conds_of_event ~act evt in
          translate_guarded_obj acc obj_process
            ~ctx ~act:condt ~event_path:(merge_event (After evt)) go,
          condf)
        afters (acc, act)
    in
    fst @@
    List.fold_left (fun (acc, act) (cond, go) ->
        let acc, evt = translate_condition acc cond in
        let condt, condf = conds_of_event ~act evt in
        translate_guarded_obj acc obj_process
          ~ctx ~act:condf ~event_path:(merge_event (Before evt)) go,
        condt)
      (acc, act) befores

let translate_operation acc (o : Ast.ctx_operation_decl) =
  let source_local_shape = shape_of_ctx_var acc o.ctx_op_source in
  Context.shape_fold (fun acc ctx ->
      let acc, src = Acc.get_derivative_var acc (fst o.ctx_op_source) ctx in
      let acc, dest_must_be_backed =
        if o.ctx_op_source_is_base then
          (* Caution: this is only correct because we reject pool
             sources from falling in this case in the syntax and in
             the first pass *)
          Acc.mark_source_as_base acc src, true
        else acc, false
      in
      let redist_process =
        translate_redists ~src ~def_dest:o.ctx_op_default_dest
          ~dest_must_be_backed
      in
      translate_guarded_obj acc redist_process
        ~ctx ~act:Condition.always ~event_path:[] o.ctx_op_guarded_redistrib)
    acc source_local_shape

let translate_comp_pool acc (p : Ast.ctx_comp_pool_decl) =
  let pool_local_shape = shape_of_ctx_var acc p.ctx_comp_pool_var in
  Context.shape_fold (fun acc ctx ->
      let acc, pool = Acc.get_derivative_var acc (fst p.ctx_comp_pool_var) ctx in
      let formula_process acc ~ctx ~act ~event_path:_ f =
        let acc, e = translate_formula ~ctx ~view:AtInstant acc f in
        Acc.register_comp_val acc ~act ~dest:pool e
      in
      translate_guarded_obj acc formula_process
        ~ctx ~act:Condition.always ~event_path:[] p.ctx_comp_pool_guarded_value)
    acc pool_local_shape

let translate_default acc (d : Ast.ctx_default_decl) =
  let source_local_shape = shape_of_ctx_var acc d.ctx_default_source in
  Context.shape_fold (fun acc ctx ->
      let acc, src = Acc.get_derivative_var acc (fst d.ctx_default_source) ctx in
      let acc, dest =
        Acc.derive_ctx_variables ~mode:Inclusive acc (fst d.ctx_default_dest) ctx
      in
      let dest = match dest with
        | ActorComp c -> c.base
        | ContextVar [dest] -> dest
        | _ -> Report.raise_error "destination derivation should have been unique"
      in
      Acc.register_default acc ~act:Condition.always
        ~src ~dest ~event_path:[])
    acc source_local_shape

let translate_deficit acc (d : Ast.ctx_deficit_decl) =
  let acc, provider =
    let prov, prov_ctx = d.ctx_deficit_provider in
    let acc, prov = Acc.derive_ctx_variables ~mode:Strict acc prov prov_ctx in
    acc, match prov with
    | ContextVar _ -> Report.raise_error "Deficit handler can only be an actor"
    | ActorComp { base; _ } -> base
  in
  let pool_local_shape = shape_of_ctx_var acc d.ctx_deficit_pool in
  Context.shape_fold (fun acc ctx ->
      let acc, pool = Acc.get_derivative_var acc (fst d.ctx_deficit_pool) ctx in
      Acc.register_deficit acc ~act:Condition.always
        ~provider ~pool ~event_path:[])
    acc pool_local_shape

let translate_value acc (v : Ast.ctx_val_decl) =
  let var, ctx = v.ctx_val_var in
  let acc, opps =
    if v.ctx_val_linear then
      let acc, (f, opps) = translate_formula acc ~ctx ~view:AtInstant v.ctx_val_formula in
      let acc = Acc.register_value acc ~act:Condition.always ~dest:var f in
      Acc.ensure_cumulation acc var, opps
    else
      let acc, (f, opps) = translate_formula acc ~ctx ~view:Cumulated v.ctx_val_formula in
      Acc.register_value acc ~act:Condition.always ~dest:var f, opps
  in
  let acc =
    match v.ctx_val_target_view with
    | None -> acc
    | Some target ->
      (* When specifying a view, adding a fake opposition version to
         force the opposing variant to exists *)
      Acc.register_opposition acc ~on:var ~target ~provider:None
        Opposition.NoChange
  in
  Opposition.Target.Map.fold (fun target (expr, provider) acc ->
      Acc.register_opposition acc ~on:var ~target ~provider
        (Opposition.Substitute
           { expr; condition = Condition.always; kind = Other }))
    opps acc

let translate_backer acc (b : Ast.ctx_backer_decl) =
  let backed, backed_ctx = b.ctx_bac_backed in
  let acc, backed = Acc.derive_ctx_variables ~mode:Strict acc backed backed_ctx in
  let backed_vars =
    match backed with
    | ActorComp { base; _ } -> [ base ]
    (* Caution: this does not handle the backing of a whole partner properly.
       We must stick to labels for now *)
    | ContextVar vars -> vars
  in
  let acc, cvar = Acc.get_cumulation_var acc b.ctx_bac_backer in
  let acc = match b.ctx_bac_advance with
    | None -> acc
    | Some advance ->
      let acc = Acc.register_advance acc cvar advance in
      match backed_vars with
      | [] -> Report.raise_internal_error "no backing target var found"
      | [backed] ->
        let acc, cbacked = Acc.get_cumulation_var acc backed in
        Acc.register_advance acc cbacked advance
      | _::_::_ -> Report.raise_error "Forbidden advance on multiple targets"
  in
  List.fold_left (fun acc backed ->
      let acc = Acc.register_dest_backing acc backed in
      Acc.register_aggregation acc ~act:Condition.always
        ~dest:b.ctx_bac_backer backed)
    acc backed_vars

let translate_declaration acc (decl : Ast.contextualized Ast.declaration) =
  match decl with
  | DVarOperation o -> translate_operation acc o
  | DVarEvent e ->
    let acc, (evt_expr, opps) = translate_event acc e.ctx_event_expr in
    let acc = Acc.register_event acc e.ctx_event_var evt_expr in
    Opposition.Target.Map.fold (fun target (expr, provider) acc ->
        Acc.register_opposition acc ~on:e.ctx_event_var ~target ~provider
          Opposition.(Substitute
                        { expr; condition = Condition.always; kind = Other }))
      opps acc
  | DVarValue v -> translate_value acc v
  | DVarPool p -> translate_comp_pool acc p
  | DVarDefault d -> translate_default acc d
  | DVarDeficit d -> translate_deficit acc d
  | DVarBacker b -> translate_backer acc b

let translate_program (Contextualized (infos, prog) : Ast.contextualized Ast.program) =
  let acc = Acc.make infos in
  let acc = List.fold_left translate_declaration acc prog in
  Acc.produce_aggregated_eqs acc
