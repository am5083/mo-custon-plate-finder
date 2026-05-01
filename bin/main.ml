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

let error_json ~plate ~msg : Yojson.Safe.t =
  `Assoc
    [
      ("plate", `String plate);
      ("error", `String msg);
      ("checked_at", `Float (Unix.time ()));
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

let print_error_text ~plate ~msg =
  Printf.printf "[ ERROR ] %-7s  %s\n" plate msg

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
     behind Imperva; sustained sub-500ms cadence reliably trips it."
  in
  Arg.(value & opt int 750 & info ~doc ~docv:"MS" [ "rate-delay" ])

let jitter_arg =
  let doc =
    "Random extra delay [0, MS] added on each request. Browsers don't \
     metronome — jitter looks more like real traffic and spreads server load."
  in
  Arg.(value & opt int 250 & info ~doc ~docv:"MS" [ "jitter" ])

let cache_arg =
  let doc =
    "Path to a sqlite cache. Omit to disable caching. Cache hits younger than \
     --ttl skip the network call (also enables resuming an interrupted scan)."
  in
  Arg.(value & opt (some string) None & info ~doc ~docv:"PATH" [ "cache" ])

let ttl_arg =
  let doc = "Cache TTL in seconds. Default: 3600 (1 hour)." in
  Arg.(
    value
    & opt float Cache.default_ttl_seconds
    & info ~doc ~docv:"SEC" [ "ttl" ])

let json_arg =
  let doc =
    "Emit JSON instead of human-readable output. In scan mode, emits one JSON \
     object per line (NDJSON), with a final summary object."
  in
  Arg.(value & flag & info ~doc [ "json" ])

let strategies_arg =
  let strategy_conv =
    Arg.enum
      [
        ("leet", `Leet);
        ("homophone", `Homophone);
        ("vowel-drop", `Vowel_drop);
        ("vd", `Vowel_drop);
        ("truncate", `Truncate);
        ("trunc", `Truncate);
        ("drop-any", `Drop_any);
        ("double", `Double);
        ("swap", `Swap);
        ("reverse", `Reverse);
        ("pad", `Pad);
        ("suffix-alpha", `Suffix_alpha);
        ("prefix-alpha", `Prefix_alpha);
        ("suffix-digits2", `Suffix_digits2);
        ("insert-alpha", `Insert_alpha);
      ]
  in
  let doc =
    "Comma-separated subset of strategies: leet, homophone, vowel-drop, \
     truncate, drop-any, double, swap, reverse, pad, suffix-alpha, \
     prefix-alpha, suffix-digits2, insert-alpha. Default: all."
  in
  Arg.(
    value
    & opt (list strategy_conv) Variations.all_strategies
    & info ~doc ~docv:"LIST" [ "strategies" ])

let max_length_arg =
  let doc = "Filter generated candidates to at most this many characters." in
  Arg.(value & opt int 7 & info ~doc ~docv:"INT" [ "max-length" ])

let max_candidates_arg =
  let doc =
    "Hard cap on the number of variation candidates. Pipeline stops adding \
     once reached."
  in
  Arg.(value & opt int 20000 & info ~doc ~docv:"N" [ "max-candidates" ])

let refresh_every_arg =
  let doc =
    "Force a full session reset (new cookies + fresh GET) every N network \
     checks. 0 disables periodic refresh."
  in
  Arg.(
    value
    & opt int Scan.default_refresh_every
    & info ~doc ~docv:"N" [ "refresh-every" ])

let max_retries_arg =
  let doc = "Per-plate retries on HTTP/parse failure before giving up." in
  Arg.(
    value
    & opt int Scan.default_max_retries
    & info ~doc ~docv:"N" [ "max-retries" ])

let progress_arg =
  let doc =
    "Append-only progress file. One JSON object per line per plate. Useful \
     for long scans you want to monitor with `tail -f`."
  in
  Arg.(value & opt (some string) None & info ~doc ~docv:"PATH" [ "progress" ])

let list_arg =
  let doc =
    "Read plates from FILE (one per line; '#' comments and blanks ignored). \
     Pass '-' for stdin. Mutually exclusive with --range and SEED."
  in
  Arg.(value & opt (some string) None & info ~doc ~docv:"FILE" [ "list"; "l" ])

let range_arg =
  let doc =
    "Numeric range LO-HI (inclusive), zero-padded to --pad width. Example: \
     0-9999 with --pad 4 generates 0000..9999. Mutually exclusive with \
     --list and SEED."
  in
  Arg.(value & opt (some string) None & info ~doc ~docv:"LO-HI" [ "range"; "r" ])

let pad_arg =
  let doc = "Zero-pad numeric range to this width." in
  Arg.(value & opt int 4 & info ~doc ~docv:"N" [ "pad" ])

(* ─── helpers ─────────────────────────────────────────────────────────── *)

let with_eio f =
  Eio_main.run @@ fun env -> Eio.Switch.run @@ fun sw -> f ~sw ~env

let with_optional_cache path f =
  match path with
  | None -> f None
  | Some p ->
      let c = Cache.open_db p in
      Fun.protect ~finally:(fun () -> Cache.close c) (fun () -> f (Some c))

let with_optional_progress path f =
  match path with
  | None -> f None
  | Some p ->
      let oc =
        open_out_gen [ Open_wronly; Open_append; Open_creat ] 0o644 p
      in
      Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () -> f (Some oc))

let parse_range s =
  match String.index_opt s '-' with
  | None -> Error "expected LO-HI (e.g. 0-9999)"
  | Some i ->
      let lo = String.sub s 0 i in
      let hi = String.sub s (i + 1) (String.length s - i - 1) in
      (try Ok (int_of_string lo, int_of_string hi)
       with _ -> Error "non-integer endpoints")

let expand_range (lo, hi) ~pad =
  if hi < lo then []
  else
    let n = hi - lo + 1 in
    List.init n (fun k -> Printf.sprintf "%0*d" pad (lo + k))

(* ─── single-plate check ──────────────────────────────────────────────── *)

let try_cache cache plate plate_type vehicle_type ttl =
  match cache with
  | None -> None
  | Some c -> Cache.lookup c ~ttl ~plate ~plate_type ~vehicle_type ()

let do_check ~session ~cache ~plate_type ~vehicle_type ~ttl plate =
  match try_cache cache plate plate_type vehicle_type ttl with
  | Some r -> (r, true)
  | None ->
      let r = Plate_check.check ~plate_type ~vehicle_type session plate in
      Option.iter (fun c -> Cache.record c r) cache;
      (r, false)

let cmd_check_run plate_type vehicle_type rate_delay jitter cache_path ttl
    json plate =
  match Plate_check.validate_plate plate with
  | Error e ->
      prerr_endline ("error: " ^ e);
      1
  | Ok plate ->
      with_optional_cache cache_path @@ fun cache ->
      with_eio @@ fun ~sw ~env ->
      let session =
        Session.create ~sw ~env ~rate_delay_ms:rate_delay ~jitter_ms:jitter
          ~base_uri ()
      in
      let r, hit =
        do_check ~session ~cache ~plate_type ~vehicle_type ~ttl plate
      in
      if json then
        print_endline (Yojson.Safe.to_string (result_json ~cache_hit:hit r))
      else print_result_text ~cache_hit:hit r;
      0

let cmd_check =
  let plate_arg =
    let doc = "Plate string (1-7 chars, A-Z 0-9, case-insensitive)." in
    Arg.(required & pos 0 (some string) None & info ~doc ~docv:"PLATE" [])
  in
  let term =
    Term.(
      const (fun pt vt rd jt cp ttl j p ->
          exit (cmd_check_run pt vt rd jt cp ttl j p))
      $ plate_type_arg $ vehicle_type_arg $ rate_delay_arg $ jitter_arg
      $ cache_arg $ ttl_arg $ json_arg $ plate_arg)
  in
  let info =
    Cmd.info "check" ~doc:"Check availability of a single plate."
  in
  Cmd.v info term

(* ─── generate ────────────────────────────────────────────────────────── *)

let cmd_generate_run strategies max_length max_candidates seed =
  let candidates =
    Variations.from_seed ~max_length ~max_candidates ~strategies seed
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
      const (fun strategies max_length max_candidates seed ->
          exit (cmd_generate_run strategies max_length max_candidates seed))
      $ strategies_arg $ max_length_arg $ max_candidates_arg $ seed_arg)
  in
  let info =
    Cmd.info "generate"
      ~doc:"Generate plate-string candidates from a seed (no network)."
  in
  Cmd.v info term

(* ─── scan ────────────────────────────────────────────────────────────── *)

let summary_json (s : Scan.summary) : Yojson.Safe.t =
  `Assoc
    [
      ("event", `String "summary");
      ("total", `Int s.total);
      ("attempted", `Int s.attempted);
      ("cache_hits", `Int s.cache_hits);
      ("available", `Int s.available);
      ("not_available", `Int s.not_available);
      ("unknown", `Int s.unknown);
      ("errors", `Int s.errors);
      ("started_at", `Float s.started_at);
      ("finished_at", `Float s.finished_at);
      ( "duration_seconds",
        `Float (s.finished_at -. s.started_at) );
    ]

let print_summary_text (s : Scan.summary) =
  let dur = s.finished_at -. s.started_at in
  Printf.eprintf
    "\n--- summary ---\n  total       : %d\n  attempted   : %d (cache hits: \
     %d)\n  available   : %d\n  not avail.  : %d\n  unknown     : %d\n  \
     errors      : %d\n  duration    : %.0fs\n"
    s.total s.attempted s.cache_hits s.available s.not_available s.unknown
    s.errors dur

let resolve_plates ~seed ~list_path ~range_str ~pad ~strategies ~max_length
    ~max_candidates =
  let sources =
    [
      Option.is_some seed;
      Option.is_some list_path;
      Option.is_some range_str;
    ]
    |> List.filter Fun.id
    |> List.length
  in
  if sources = 0 then
    Error "must provide one of: SEED, --list FILE, --range LO-HI"
  else if sources > 1 then
    Error "SEED, --list, and --range are mutually exclusive"
  else
    match (seed, list_path, range_str) with
    | Some s, _, _ ->
        Ok
          (Variations.from_seed ~max_length ~max_candidates ~strategies s)
    | _, Some p, _ -> Ok (Scan.read_list p)
    | _, _, Some r -> (
        match parse_range r with
        | Error e -> Error e
        | Ok lohi -> Ok (expand_range lohi ~pad))
    | _ -> assert false

let cmd_scan_run plate_type vehicle_type rate_delay jitter cache_path ttl
    json refresh_every max_retries progress_path strategies max_length
    max_candidates list_path range_str pad seed =
  match
    resolve_plates ~seed ~list_path ~range_str ~pad ~strategies ~max_length
      ~max_candidates
  with
  | Error e ->
      prerr_endline ("error: " ^ e);
      2
  | Ok plates ->
      let plates =
        List.filter_map
          (fun p ->
            match Plate_check.validate_plate p with
            | Ok v -> Some v
            | Error _ -> None)
          plates
      in
      if plates = [] then begin
        prerr_endline "no valid candidates";
        1
      end
      else
        with_optional_cache cache_path @@ fun cache ->
        with_optional_progress progress_path @@ fun progress_oc ->
        with_eio @@ fun ~sw ~env ->
        let session =
          Session.create ~sw ~env ~rate_delay_ms:rate_delay
            ~jitter_ms:jitter ~base_uri ()
        in
        if not json then
          Printf.eprintf
            "scanning %d candidates (rate ~%dms±%dms, refresh-every %d, \
             max-retries %d)\n%!"
            (List.length plates) rate_delay jitter refresh_every max_retries;
        let emit_progress json_obj =
          match progress_oc with
          | None -> ()
          | Some oc ->
              output_string oc (Yojson.Safe.to_string json_obj);
              output_char oc '\n';
              flush oc
        in
        let on_outcome _i plate (outcome : Scan.outcome) =
          match outcome with
          | Ok_result (r, hit) ->
              let j = result_json ~cache_hit:hit r in
              if json then print_endline (Yojson.Safe.to_string j)
              else print_result_text ~cache_hit:hit r;
              emit_progress j
          | Err msg ->
              let j = error_json ~plate ~msg in
              if json then print_endline (Yojson.Safe.to_string j)
              else print_error_text ~plate ~msg;
              emit_progress j
        in
        let summary =
          Scan.run ~plate_type ~vehicle_type ?cache ~ttl ~refresh_every
            ~max_retries ~on_outcome session plates
        in
        if json then
          print_endline (Yojson.Safe.to_string (summary_json summary))
        else print_summary_text summary;
        if summary.errors > 0 then 3 else 0

let cmd_scan =
  let seed_arg =
    let doc =
      "Seed string. Generates variations using --strategies. Mutually \
       exclusive with --list and --range."
    in
    Arg.(value & pos 0 (some string) None & info ~doc ~docv:"SEED" [])
  in
  let term =
    Term.(
      const (fun pt vt rd jt cp ttl j re mr pp s ml mc l r pad seed ->
          exit
            (cmd_scan_run pt vt rd jt cp ttl j re mr pp s ml mc l r pad seed))
      $ plate_type_arg $ vehicle_type_arg $ rate_delay_arg $ jitter_arg
      $ cache_arg $ ttl_arg $ json_arg $ refresh_every_arg
      $ max_retries_arg $ progress_arg $ strategies_arg $ max_length_arg
      $ max_candidates_arg $ list_arg $ range_arg $ pad_arg $ seed_arg)
  in
  let info =
    Cmd.info "scan"
      ~doc:"Check many plates: from a seed, a file, stdin, or a numeric range."
      ~man:
        [
          `S Manpage.s_description;
          `P
            "Sources (mutually exclusive): positional SEED (variations), \
             --list FILE or '-' (one per line), --range LO-HI (with --pad).";
          `P
            "Reuses one HTTP session across candidates: the type/vehicle \
             setup runs once, then each plate is two POSTs (View + Check). \
             Sessions get a full reset every --refresh-every network checks \
             so cookies don't accumulate suspicion.";
          `P
            "On per-plate failure, retries up to --max-retries times after a \
             full session reset. Persistent failures are recorded as Err and \
             the scan continues — use --cache to resume later without \
             re-checking what already succeeded.";
          `S Manpage.s_examples;
          `Pre "  Seed-based:";
          `Pre "    mo-plate-finder scan DAVE --cache plates.sqlite";
          `Pre "";
          `Pre "  0000..9999, JSON, with progress file:";
          `Pre
            "    mo-plate-finder scan --range 0-9999 --pad 4 \
             --cache plates.sqlite --progress scan.ndjson --json";
          `Pre "";
          `Pre "  From stdin:";
          `Pre
            "    cat plates.txt | mo-plate-finder scan --list - \
             --cache plates.sqlite";
        ]
  in
  Cmd.v info term

(* ─── group ───────────────────────────────────────────────────────────── *)

let main_cmd =
  let info =
    Cmd.info "mo-plate-finder" ~version:"0.2.0"
      ~doc:"Check Missouri DOR personalized plate availability."
  in
  Cmd.group info [ cmd_check; cmd_generate; cmd_scan ]

let () = exit (Cmd.eval' main_cmd)
