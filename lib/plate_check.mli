(** Drives the 5-step availability flow against a Session. *)

type result = {
  plate : string;
  plate_type : int;
  vehicle_type : int;
  availability : Form_parser.availability;
  checked_at : float;
}

val default_plate_type : int
(** 8 = Regular Personalized *)

val default_vehicle_type : int
(** 82 = Passenger *)

val validate_plate : string -> (string, string) Stdlib.result
(** Uppercase, strip whitespace, ensure 1-7 chars in [A-Z0-9]. *)

val check :
  ?plate_type:int ->
  ?vehicle_type:int ->
  Session.t ->
  string ->
  result
