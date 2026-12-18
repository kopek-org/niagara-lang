
module OppositionTarget = struct
  module M0 = struct
    type t =
      | Partner of Variable.t
      | Group of string

    let compare t1 t2 =
      match t1, t2 with
      | Partner _, Group _ -> -1
      | Group _, Partner _ -> 1
      | Partner p1, Partner p2 -> Variable.compare p1 p2
      | Group g1, Group g2 -> String.compare g1 g2
  end

  include M0
  module Map = Map.Make(M0)

end

type op_kind =
  | Quotepart of R.t
  | Bonus of Variable.Set.t
  | Default of Condition.t R.Map.t
  | Deficit of Condition.t R.Map.t

type event_loc =
  | Before of Variable.t
  | After of Variable.t
  | When of Variable.t

type origin =
  | Named of string
  | LabelOfPartner of { partner : Variable.t; label : string }
  | Cumulative of Variable.t
  | AnonEvent
  | Peeking of Variable.t
  | RisingEvent of Variable.t
  | ContextSpecialized of { origin : Variable.t; context : Context.Group.t }
  | OperationDetail of {
      op_kind : op_kind;
      condition : event_loc list;
      source : Variable.t;
      target : Variable.t
    }
  | LocalValuation of {
      target : Variable.t;
      deps : Variable.Set.t;
    }
  | OperationSum of { source : Variable.t; target : Variable.t }
  | RepartitionSum of Variable.t
  | DeficitSum of Variable.t
  | StagedRepartition of { rep : Variable.t; stage : Condition.t }
  | PoolStage of Variable.t
  | TemporalConstraint of event_loc
  | ConditionExistential
  | OpposingVariant of { target : OppositionTarget.t; origin : Variable.t; variant : origin }
  | OppositionDelta of { target : OppositionTarget.t; provider : Variable.t }

type partner_role = Provider | Receiver

type kind =
  | Partner of partner_role
  | ParameterInput of { shadow : bool }
  | PoolInput of { shadow : bool }
  | PoolIntermediate of { shadow : bool }
  | Intermediary
  | Computed of { shadow : bool }
  | Value of { observable : bool; cumulative : bool }
  | Event
  | Constant

type t = {
  origin : origin;
  typ : ValueType.t;
  kind : kind;
  phantom : bool;
}

type collection = t Variable.Map.t


type classify =
  | Flow       (* Variable having a proper step value (linear or not) *)
  | Cumul      (* Variable representing cumulative valuation on each step *)
  | Const      (* Variable having the same valuation at every step *)
  | Activation (* Variable for event valuation *)

let classify t =
  let rec classify_origin = function
    | OpposingVariant { variant; _ }
      -> classify_origin variant
    | Cumulative _
      -> Cumul
    | AnonEvent | Peeking _ | RisingEvent _
      -> Activation
    | Named _ | LabelOfPartner _ | ContextSpecialized _ | OperationDetail _
    | LocalValuation _ | OperationSum _ | RepartitionSum _ | DeficitSum _
    | StagedRepartition _ | PoolStage _ | ConditionExistential
    | OppositionDelta _ | TemporalConstraint _
      -> Flow
  in
  match t.kind with
  | Constant -> Const
  | Event -> Activation
  | Value { cumulative = true; _ } -> Cumul
  | Partner _ | ParameterInput _ | PoolInput _
  | PoolIntermediate _ | Intermediary | Computed _ | Value _
    -> classify_origin t.origin

let is_input t =
  match t.kind with
  | ParameterInput { shadow  = false }
  | PoolInput { shadow  = false } -> true
  | _ -> false

let is_pool ?(even_shadowed=false) t =
  match t.kind with
  | PoolInput { shadow } | PoolIntermediate { shadow }
  | Computed { shadow } ->
    even_shadowed || not shadow
  | _ -> false

let is_partner t =
  match t.kind with
  | Partner _ -> true
  | _ -> false

let is_provider t =
  match t.kind with
  | Partner Provider -> true
  | _ -> false

let is_event t = t.kind = Event

let is_constant t = t.kind = Constant

let is_original_partner t =
  match t.kind, t.origin with
  | Partner Receiver, Named s -> Some s
  | _ -> None

let rec get_name coll v =
  match Variable.Map.find_opt v coll with
  | None -> None
  | Some t ->
    match t.origin with
    | Named name -> Some name
    | LabelOfPartner { partner; _ } -> get_name coll partner
    | Cumulative v -> get_name coll v
    | AnonEvent -> None
    | Peeking v -> get_name coll v
    | RisingEvent v -> get_name coll v
    | ContextSpecialized { origin; _ } -> get_name coll origin
    | OperationDetail _ -> None
    | LocalValuation _ -> None
    | OperationSum _ -> None
    | RepartitionSum _ -> None
    | DeficitSum _ -> None
    | StagedRepartition _ -> None
    | PoolStage _ -> None
    | ConditionExistential -> None
    | TemporalConstraint _ -> None
    | OpposingVariant { origin; _ } -> get_name coll origin
    | OppositionDelta _ -> None

let print fmt t =
  let open Format in
  match t.origin with
  | Named name -> pp_print_string fmt name
  | LabelOfPartner { partner; label } ->
    fprintf fmt "%d$%s" (Variable.uid partner) label
  | Cumulative v ->
    fprintf fmt "#%d" (Variable.uid v)
  | AnonEvent -> pp_print_string fmt "anon_event"
  | Peeking v -> fprintf fmt "@%d" (Variable.uid v)
  | RisingEvent v -> fprintf fmt "^%d" (Variable.uid v)
  | ContextSpecialized { origin; context } ->
    fprintf fmt "%d(%a)" (Variable.uid origin) Context.Group.print context
  | OperationDetail { source; target; op_kind; condition = _ } ->
    fprintf fmt "[%d->%d]%s" (Variable.uid source) (Variable.uid target)
      (match op_kind with
       | Quotepart _ -> "%"
       | Bonus _ -> "$"
       | Default _ -> "?"
       | Deficit _ -> "!")
  | LocalValuation { target; deps = _ } ->
    fprintf fmt "[=%d]" (Variable.uid target)
  | OperationSum { source; target } ->
    fprintf fmt "[%d->%d]*" (Variable.uid source) (Variable.uid target)
  | RepartitionSum v -> fprintf fmt "%d->*" (Variable.uid v)
  | DeficitSum v -> fprintf fmt "%d->!" (Variable.uid v)
  | StagedRepartition { rep; _ } -> fprintf fmt "~>%d" (Variable.uid rep)
  | PoolStage v -> fprintf fmt "~%d~" (Variable.uid v)
  | ConditionExistential ->
    fprintf fmt "`E"
  | TemporalConstraint event_loc ->
    (match event_loc with
     | Before e -> fprintf fmt "<|e%d" (Variable.uid e)
     | After e -> fprintf fmt "|>e%d" (Variable.uid e)
     | When e -> fprintf fmt "=|%d" (Variable.uid e))
  | OpposingVariant { target; origin; variant = _ } ->
    fprintf fmt "%d<%s>" (Variable.uid origin)
      (match target with
       | Partner p -> string_of_int (Variable.uid p)
       | Group g -> g)
  | OppositionDelta { target; provider = _ } ->
    fprintf fmt "\u{0394}%s"
      (match target with
       | Partner p -> string_of_int (Variable.uid p)
       | Group g -> g)

let get_any_name coll v =
  match get_name coll v with
  | Some n -> n
  | None -> Format.asprintf "%a" print (Variable.Map.find v coll)

let opposition_target_name infos (target : OppositionTarget.t) =
  match target with
  | Group g -> g
  | Partner p ->
    match get_name infos p with
    | None -> assert false (* Partners always have a name *)
    | Some n -> n
