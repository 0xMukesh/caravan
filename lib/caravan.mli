type config

val parse_config : path:string -> (config, Caravan_error.t) result
val build : config -> unit
val pp_error : Caravan_error.t -> unit
