
module OppositionTarget : sig
  type t =
  | Partner of Variable.t
  | Group of string

  val compare : t -> t -> int

  module Map : Map.S with type key = t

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
  (** Phantom value means that this value should not affect other
      parts of a program, other than value that depends on it (also
      phantoms, I think) *)
}

type collection = t Variable.Map.t

type classify =
  | Flow       (** Variable having a proper step value (linear or not) *)
  | Cumul      (** Variable representing cumulative valuation on each step *)
  | Const      (** Variable having the same valuation at every step *)
  | Activation (** Variable for event valuation *)

val classify : t -> classify

val is_input : t -> bool
val is_pool : ?even_shadowed:bool -> t -> bool
val is_partner : t -> bool
val is_provider : t -> bool
val is_event : t -> bool
val is_constant : t -> bool

(** Returns the name of the partner if this is a receiving partner (i.e. a
    partner of the original project), otherwise returns [None]. *)
val is_original_partner : t -> string option

val get_name : collection -> Variable.t -> string option
val get_any_name : collection -> Variable.t -> string
val opposition_target_name : collection -> OppositionTarget.t -> string


val print : Format.formatter -> t -> unit
