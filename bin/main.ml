open Mo_plate_finder
open Cmdliner

let base_uri = Uri.of_string "https://sa.dor.mo.gov/mv/plates4u/available.aspx"

(* ─── output helpers ──────────────────────────────────────────────────── *)

let avail_bool = function
  | Form_parser.Available -> Some true
  | Not_available -> Some false
  | Unknown_message _ -> None

let avail_message = function
  | Form_parser.Available -> "available"
  | Not_available -> "not available"
  | Unknown_message m -> m

let result_json ~cache_hit (r : Plate_check.result) : Yojson.Safe.t =
  `Assoc
    [
      ("plate", `String r.plate);
      ("plate_type", `Int r.plate_type);
      ("vehicle_type", `Int r.vehicle_type);
      ( "available",
        match avail_bool r.availability with
        | Some b -> `Bool b
        | None -> `Null );
      ("message", `String (avail_message r.availability));
      ("checked_at", `Float r.checked_at);
      ("cache_hit", `Bool cache_hit);
    ]

let print_result_text ~cache_hit (r : Plate_check.result) =
  let mark =
    match r.availability with
    | Available -> "[AVAILABLE]"
    | Not_available -> "[ taken  ]"
    | Unknown_message _ -> "[unknown ]"
  in
  let suffix = if cache_hit then " (cached)" else "" in
  Printf.printf "%s %-7s  %s%s\n" mark r.plate (avail_message r.availability)
    suffix

let print_result ~json ~cache_hit r =
  if json then
    print_endline (Yojson.Safe.to_string (result_json ~cache_hit r))
  else print_result_text ~cache_hit r

(* ─── shared options ──────────────────────────────────────────────────── *)

let plate_type_arg =
  let doc = "Plate type ID. 8 = Regular Personalized." in
  Arg.(
    value
    & opt int Plate_check.default_plate_type
    & info ~doc ~docv:"INT" [ "plate-type" ])

let vehicle_type_arg =
  let doc = "Vehicle type ID. 82 = Passenger." in
  Arg.(
    value
    & opt int Plate_check.default_vehicle_type
    & info ~doc ~docv:"INT" [ "vehicle-type" ])

let rate_delay_arg =
  let doc =
    "Minimum delay between requests, in milliseconds. The MO DOR site sits \
     behind Imperva; faster than ~1s tends to provoke silent rejections."
  in
  Arg.(value & opt int 1500 & info ~doc ~docv:"MS" [ "rate-delay" ])

let cache_arg =
  let doc =
    "Path to a sqlite cache. Omit to disable caching. Cache hits older than \
     --ttl are ignored."
  in
  Arg.(value & opt (some string) None & info ~doc ~docv:"PATH" [ "cache" ])

let ttl_arg =
  let doc = "Cache TTL in seconds. Default: 3600 (1 hour)." in
  Arg.(
    value
    & opt float Cache.default_ttl_seconds
    & info ~doc ~docv:"SEC" [ "ttl" ])

let json_arg =
  let doc = "Emit JSON instead of human-readable output." in
  Arg.(value & flag & info ~doc [ "json" ])

let strategies_arg =
  let strategy_conv =
    Arg.enum
      [
        ("leet", `Leet);
        ("vowel-drop", `Vowel_drop);
        ("vd", `Vowel_drop);
        ("truncate", `Truncate);
        ("trunc", `Truncate);
        ("pad", `Pad);
      ]
  in
  let doc =
    "Comma-separated subset of: leet, vowel-drop, truncate, pad. Default: all."
  in
  Arg.(
    value
    & opt (list strategy_conv) [ `Leet; `Vowel_drop; `Truncate; `Pad ]
    & info ~doc ~docv:"LIST" [ "strategies" ])

let max_length_arg =
  let doc = "Filter generated candidates to at most this many characters." in
  Arg.(value & opt int 7 & info ~doc ~docv:"INT" [ "max-length" ])

(* ─── command implementations ─────────────────────────────────────────── *)

let with_eio f =
  Eio_main.run @@ fun env -> Eio.Switch.run @@ fun sw -> f ~sw ~env

let with_optional_cache path f =
  match path with
  | None -> f None
  | Some p ->
      let c = Cache.open_db p in
      Fun.protect ~finally:(fun () -> Cache.close c) (fun () -> f (Some c))

let try_cache cache plate plate_type vehicle_type ttl =
  match cache with
  | None -> None
  | Some c ->
      Cache.lookup c ~ttl ~plate ~plate_type ~vehicle_type ()

let do_check ~session ~cache ~plate_type ~vehicle_type ~ttl plate =
  match try_cache cache plate plate_type vehicle_type ttl with
  | Some r -> (r, true)
  | None ->
      let r = Plate_check.check ~plate_type ~vehicle_type session plate in
      Option.iter (fun c -> Cache.record c r) cache;
      (r, false)

let cmd_check_run plate_type vehicle_type rate_delay cache_path ttl json plate
    =
  match Plate_check.validate_plate plate with
  | Error e ->
      prerr_endline ("error: " ^ e);
      1
  | Ok plate ->
      with_optional_cache cache_path @@ fun cache ->
      with_eio @@ fun ~sw ~env ->
      let session =
        Session.create ~sw ~env ~rate_delay_ms:rate_delay ~base_uri ()
      in
      let r, hit =
        do_check ~session ~cache ~plate_type ~vehicle_type ~ttl plate
      in
      print_result ~json ~cache_hit:hit r;
      0

let cmd_check =
  let plate_arg =
    let doc = "Plate string (1-7 chars, A-Z 0-9, case-insensitive)." in
    Arg.(required & pos 0 (some string) None & info ~doc ~docv:"PLATE" [])
  in
  let term =
    Term.(
      const (fun pt vt rd cp ttl j p ->
          exit (cmd_check_run pt vt rd cp ttl j p))
      $ plate_type_arg $ vehicle_type_arg $ rate_delay_arg $ cache_arg
      $ ttl_arg $ json_arg $ plate_arg)
  in
  let info =
    Cmd.info "check" ~doc:"Check availability of a single plate."
      ~man:
        [
          `S Manpage.s_description;
          `P
            "Walks the 5-stage MO DOR flow (GET → plate-type postback → \
             vehicle postback → View → Check Availability).";
          `P
            "Use --cache to deduplicate against a sqlite TTL cache. \
             Availability changes the moment someone else reserves, so the \
             default TTL is short.";
        ]
  in
  Cmd.v info term

let cmd_generate_run strategies max_length seed =
  let candidates =
    Variations.from_seed ~max_length ~strategies seed
  in
  List.iter print_endline candidates;
  0

let cmd_generate =
  let seed_arg =
    let doc = "Seed string." in
    Arg.(required & pos 0 (some string) None & info ~doc ~docv:"SEED" [])
  in
  let term =
    Term.(
      const (fun strategies max_length seed ->
          exit (cmd_generate_run strategies max_length seed))
      $ strategies_arg $ max_length_arg $ seed_arg)
  in
  let info =
    Cmd.info "generate"
      ~doc:"Generate plate-string candidates from a seed (no network)."
  in
  Cmd.v info term

let cmd_scan_run plate_type vehicle_type rate_delay cache_path ttl json
    strategies max_length seed =
  let candidates =
    Variations.from_seed ~max_length ~strategies seed
  in
  if candidates = [] then begin
    prerr_endline "no candidates generated";
    1
  end
  else
    with_optional_cache cache_path @@ fun cache ->
    with_eio @@ fun ~sw ~env ->
    let session =
      Session.create ~sw ~env ~rate_delay_ms:rate_delay ~base_uri ()
    in
    if not json then
      Printf.eprintf "scanning %d candidates (rate %dms)…\n%!"
        (List.length candidates) rate_delay;
    let json_results = ref [] in
    List.iter
      (fun plate ->
        match
          try Some (do_check ~session ~cache ~plate_type ~vehicle_type ~ttl plate)
          with
          | Failure msg ->
              Printf.eprintf "[error  ] %s: %s\n%!" plate msg;
              None
        with
        | None -> ()
        | Some (r, hit) ->
            if json then
              json_results := result_json ~cache_hit:hit r :: !json_results
            else print_result ~json:false ~cache_hit:hit r)
      candidates;
    if json then
      print_endline
        (Yojson.Safe.to_string (`List (List.rev !json_results)));
    0

let cmd_scan =
  let seed_arg =
    let doc = "Seed string." in
    Arg.(required & pos 0 (some string) None & info ~doc ~docv:"SEED" [])
  in
  let term =
    Term.(
      const (fun pt vt rd cp ttl j strats maxl s ->
          exit
            (cmd_scan_run pt vt rd cp ttl j strats maxl s))
      $ plate_type_arg $ vehicle_type_arg $ rate_delay_arg $ cache_arg
      $ ttl_arg $ json_arg $ strategies_arg $ max_length_arg $ seed_arg)
  in
  let info =
    Cmd.info "scan"
      ~doc:"Generate variations from SEED and check each one's availability."
      ~man:
        [
          `S Manpage.s_description;
          `P
            "Composition of `generate` and `check`. Reuses one HTTP session \
             across all candidates so the type/vehicle setup happens once.";
          `S Manpage.s_examples;
          `Pre "  mo-plate-finder scan DAVE --cache plates.sqlite --json";
        ]
  in
  Cmd.v info term

let main_cmd =
  let info =
    Cmd.info "mo-plate-finder" ~version:"0.1.0"
      ~doc:"Check Missouri DOR personalized plate availability."
  in
  Cmd.group info [ cmd_check; cmd_generate; cmd_scan ]

let () = exit (Cmd.eval' main_cmd)
