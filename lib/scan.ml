type outcome =
  | Ok_result of Plate_check.result * bool
  | Err of string

type summary = {
  total : int;
  attempted : int;
  cache_hits : int;
  available : int;
  not_available : int;
  unknown : int;
  errors : int;
  started_at : float;
  finished_at : float;
}

let default_refresh_every = 200
let default_max_retries = 2

let read_list path =
  let lines =
    if path = "-" then
      let rec loop acc =
        match In_channel.input_line stdin with
        | None -> List.rev acc
        | Some l -> loop (l :: acc)
      in
      loop []
    else
      let ic = open_in path in
      Fun.protect
        ~finally:(fun () -> close_in_noerr ic)
        (fun () ->
          let rec loop acc =
            match In_channel.input_line ic with
            | None -> List.rev acc
            | Some l -> loop (l :: acc)
          in
          loop [])
  in
  lines
  |> List.filter_map (fun raw ->
         let s = String.trim raw in
         if s = "" || (String.length s > 0 && s.[0] = '#') then None
         else Some (String.uppercase_ascii s))

let bump_avail s = function
  | Form_parser.Available -> { s with available = s.available + 1 }
  | Not_available -> { s with not_available = s.not_available + 1 }
  | Unknown_message _ -> { s with unknown = s.unknown + 1 }

let run ?(plate_type = Plate_check.default_plate_type)
    ?(vehicle_type = Plate_check.default_vehicle_type) ?cache
    ?(ttl = Cache.default_ttl_seconds)
    ?(refresh_every = default_refresh_every)
    ?(max_retries = default_max_retries) ~on_outcome session plates =
  let total = List.length plates in
  let s = ref {
    total;
    attempted = 0;
    cache_hits = 0;
    available = 0;
    not_available = 0;
    unknown = 0;
    errors = 0;
    started_at = Unix.time ();
    finished_at = 0.0;
  } in
  let net_checks = ref 0 in
  List.iteri
    (fun i plate ->
      let cached =
        match cache with
        | Some c -> Cache.lookup c ~ttl ~plate ~plate_type ~vehicle_type ()
        | None -> None
      in
      let outcome =
        match cached with
        | Some r ->
            s := { !s with cache_hits = !s.cache_hits + 1 };
            s := bump_avail !s r.availability;
            Ok_result (r, true)
        | None ->
            if refresh_every > 0
               && !net_checks > 0
               && !net_checks mod refresh_every = 0
            then
              (try
                 Plate_check.full_reset ~plate_type ~vehicle_type session
               with _ -> ());
            incr net_checks;
            (match
               Plate_check.try_check ~plate_type ~vehicle_type ~max_retries
                 session plate
             with
            | Ok r ->
                (match cache with
                | Some c -> Cache.record c r
                | None -> ());
                s := bump_avail !s r.availability;
                Ok_result (r, false)
            | Error msg ->
                s := { !s with errors = !s.errors + 1 };
                Err msg)
      in
      s := { !s with attempted = !s.attempted + 1 };
      on_outcome i plate outcome)
    plates;
  s := { !s with finished_at = Unix.time () };
  !s
