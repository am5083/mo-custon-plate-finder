(** Batched plate scan with cache reuse, periodic session refresh, and
    per-plate retry. Designed for runs of 1k-10k plates that take hours to
    complete and may hit transient blocks. *)

type outcome =
  | Ok_result of Plate_check.result * bool  (** result, cache_hit *)
  | Err of string

type summary = {
  total : int;
  attempted : int;            (** outcomes produced (including cached) *)
  cache_hits : int;
  available : int;
  not_available : int;
  unknown : int;
  errors : int;
  started_at : float;
  finished_at : float;
}

val default_refresh_every : int
(** 200 — full session reset roughly every 200 network checks. *)

val default_max_retries : int
(** 2 — per-plate retries on parse/HTTP failure before recording an Err. *)

val run :
  ?plate_type:int ->
  ?vehicle_type:int ->
  ?cache:Cache.t ->
  ?ttl:float ->
  ?refresh_every:int ->
  ?max_retries:int ->
  on_outcome:(int -> string -> outcome -> unit) ->
  Session.t ->
  string list ->
  summary
(** Drives the scan. [on_outcome i plate outcome] fires for each plate in
    order (cache hits included). The caller is responsible for printing,
    logging to file, etc. *)

val read_list : string -> string list
(** Read plates from a file path, or stdin if path = "-". One per line.
    Blank lines and lines starting with '#' are skipped. Whitespace is
    trimmed. Each plate is uppercased; invalid plates are silently dropped
    here — validation is per-plate during scan. *)
