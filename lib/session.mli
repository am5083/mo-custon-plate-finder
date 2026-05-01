(** Session against the MO DOR availability form.

    Holds a cookie jar plus the most recently parsed hidden fields, and
    rate-limits outgoing requests. Each post automatically injects the latest
    __VIEWSTATE / __EVENTVALIDATION / __VIEWSTATEGENERATOR / __LASTFOCUS pulled
    from the previous response, plus all stored cookies.

    Redirects are followed manually, preserving POST method (curl's default
    rewrites POST→GET on 301, which silently breaks ASP.NET state). *)

type t

val create :
  sw:Eio.Switch.t ->
  env:Eio_unix.Stdenv.base ->
  ?rate_delay_ms:int ->
  ?user_agent:string ->
  base_uri:Uri.t ->
  unit ->
  t

val refresh : t -> Form_parser.form_state
(** GET base_uri, parse, update tokens & cookies, return state. *)

val post :
  t ->
  event_target:string ->
  fields:(string * string) list ->
  unit ->
  Form_parser.form_state
(** POST with current hidden fields + given event target + user fields. *)

val raw_post :
  t ->
  event_target:string ->
  fields:(string * string) list ->
  unit ->
  string
(** Same as post but returns the raw body (for debugging / unparseable responses). *)

val state : t -> Form_parser.form_state option

val cookie_count : t -> int
