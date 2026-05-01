module C = Caqti_type
module Q = Caqti_request.Infix

let default_ttl_seconds = 3600.0

type t = (module Caqti_blocking.CONNECTION)

let or_die = function
  | Ok x -> x
  | Error e -> failwith (Caqti_error.show e)

let create_table_req =
  Q.(C.unit ->. C.unit)
    {|CREATE TABLE IF NOT EXISTS checks (
        plate TEXT NOT NULL,
        plate_type INTEGER NOT NULL,
        vehicle_type INTEGER NOT NULL,
        available INTEGER NOT NULL,
        message TEXT NOT NULL,
        checked_at REAL NOT NULL,
        PRIMARY KEY (plate, plate_type, vehicle_type)
      )|}

let upsert_req =
  Q.(C.(t6 string int int int string float) ->. C.unit)
    {|INSERT INTO checks (plate, plate_type, vehicle_type, available, message, checked_at)
      VALUES (?, ?, ?, ?, ?, ?)
      ON CONFLICT(plate, plate_type, vehicle_type) DO UPDATE SET
        available = excluded.available,
        message = excluded.message,
        checked_at = excluded.checked_at|}

let lookup_req =
  Q.(C.(t3 string int int) ->? C.(t3 int string float))
    {|SELECT available, message, checked_at
      FROM checks
      WHERE plate = ? AND plate_type = ? AND vehicle_type = ?|}

let purge_req =
  Q.(C.float ->. C.unit) {|DELETE FROM checks WHERE checked_at < ?|}

let count_req = Q.(C.unit ->! C.int) {|SELECT COUNT(*) FROM checks|}

let open_db path =
  let uri = Uri.of_string ("sqlite3://" ^ path) in
  let conn = Caqti_blocking.connect uri |> or_die in
  let module Conn = (val conn) in
  let _ = Conn.exec create_table_req () |> or_die in
  conn

let close (t : t) =
  let module Conn = (val t) in
  match Conn.disconnect () with _ -> ()

let availability_to_int = function
  | Form_parser.Available -> 1
  | Not_available -> 0
  | Unknown_message _ -> 2

let availability_of_int ~msg = function
  | 1 -> Form_parser.Available
  | 0 -> Not_available
  | _ -> Unknown_message msg

let record (t : t) (r : Plate_check.result) =
  let module Conn = (val t) in
  let av = availability_to_int r.availability in
  let msg =
    match r.availability with
    | Form_parser.Unknown_message m -> m
    | Available -> "available"
    | Not_available -> "not_available"
  in
  let _ =
    Conn.exec upsert_req
      (r.plate, r.plate_type, r.vehicle_type, av, msg, r.checked_at)
    |> or_die
  in
  ()

let lookup (t : t) ?(ttl = default_ttl_seconds) ~plate ~plate_type
    ~vehicle_type () =
  let module Conn = (val t) in
  match
    Conn.find_opt lookup_req (plate, plate_type, vehicle_type) |> or_die
  with
  | None -> None
  | Some (av, msg, checked_at) ->
      let now = Unix.time () in
      if now -. checked_at >= ttl then None
      else
        Some
          {
            Plate_check.plate;
            plate_type;
            vehicle_type;
            availability = availability_of_int ~msg av;
            checked_at;
          }

let purge_expired (t : t) ?(ttl = default_ttl_seconds) () =
  let module Conn = (val t) in
  let cutoff = Unix.time () -. ttl in
  let before = Conn.find count_req () |> or_die in
  let _ = Conn.exec purge_req cutoff |> or_die in
  let after = Conn.find count_req () |> or_die in
  before - after
