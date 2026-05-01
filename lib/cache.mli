(** SQLite-backed cache for plate availability checks.

    TTL is short by default — availability changes the moment someone else
    reserves the same plate, so a stale cache hit is meaningfully wrong.

    Synchronous (caqti.blocking). Sqlite ops are fast; we trade a tiny pause in
    the eio loop for vastly simpler types. *)

type t

val default_ttl_seconds : float
(** 3600.0 — one hour. *)

val open_db : string -> t

val close : t -> unit

val lookup :
  t ->
  ?ttl:float ->
  plate:string ->
  plate_type:int ->
  vehicle_type:int ->
  unit ->
  Plate_check.result option

val record : t -> Plate_check.result -> unit

val purge_expired : t -> ?ttl:float -> unit -> int
