open Mo_plate_finder

let read_file path =
  let ic = open_in path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> In_channel.input_all ic)

let load name = read_file (Filename.concat "../samples" name)

let stage_to_string = function
  | Form_parser.Stage_initial -> "initial"
  | Stage_type_selected -> "type_selected"
  | Stage_vehicle_selected -> "vehicle_selected"
  | Stage_view_done -> "view_done"
  | Stage_check_done -> "check_done"

let availability_to_string = function
  | Some Form_parser.Available -> "available"
  | Some Not_available -> "not_available"
  | Some (Unknown_message m) -> "unknown:" ^ m
  | None -> "none"

let parse_or_fail html =
  match Form_parser.parse html with
  | Ok s -> s
  | Error e -> Alcotest.failf "parse failed: %s" e

let test_initial () =
  let s = parse_or_fail (load "initial.html") in
  Alcotest.(check bool)
    "viewstate present" true
    (String.length s.hidden.viewstate > 0);
  Alcotest.(check bool)
    "eventvalidation present" true
    (String.length s.hidden.eventvalidation > 0);
  Alcotest.(check string)
    "viewstategenerator" "885B43E6" s.hidden.viewstategenerator;
  Alcotest.(check string) "stage" "initial" (stage_to_string s.stage);
  Alcotest.(check int) "letters empty" 0 (Array.length s.letters);
  Alcotest.(check bool)
    "Regular Personalized listed" true
    (List.exists
       (fun (o : Form_parser.option_item) -> o.label = "Regular Personalized")
       s.plate_types)

let test_after_type () =
  let s = parse_or_fail (load "after_type.html") in
  Alcotest.(check string) "stage" "type_selected" (stage_to_string s.stage);
  Alcotest.(check bool)
    "plate type 8 selected" true
    (List.exists
       (fun (o : Form_parser.option_item) -> o.selected && o.value = "8")
       s.plate_types);
  Alcotest.(check bool)
    "vehicle dropdown present" true
    (List.length s.vehicle_types > 0);
  Alcotest.(check int) "letters not yet" 0 (Array.length s.letters)

let test_after_vehicle () =
  let s = parse_or_fail (load "after_vehicle.html") in
  Alcotest.(check string)
    "stage" "vehicle_selected" (stage_to_string s.stage);
  Alcotest.(check int) "letters revealed" 7 (Array.length s.letters);
  Alcotest.(check bool)
    "vehicle 82 selected" true
    (List.exists
       (fun (o : Form_parser.option_item) -> o.selected && o.value = "82")
       s.vehicle_types)

let test_after_view () =
  let s = parse_or_fail (load "after_view.html") in
  Alcotest.(check string) "stage" "view_done" (stage_to_string s.stage);
  Alcotest.(check string) "Let1=T" "T" s.letters.(0);
  Alcotest.(check string) "Let2=E" "E" s.letters.(1);
  Alcotest.(check string) "Let3=S" "S" s.letters.(2);
  Alcotest.(check string) "Let4=T" "T" s.letters.(3);
  Alcotest.(check string) "Let5 empty" "" s.letters.(4)

let test_after_check () =
  let s = parse_or_fail (load "after_check.html") in
  Alcotest.(check string) "stage" "check_done" (stage_to_string s.stage);
  Alcotest.(check string)
    "TEST not available" "not_available"
    (availability_to_string s.availability)

let test_hidden_only () =
  let html = load "after_view.html" in
  match Form_parser.hidden_only html with
  | Error e -> Alcotest.failf "hidden_only: %s" e
  | Ok h -> Alcotest.(check bool) "vs present" true (String.length h.viewstate > 0)

let test_validate_plate () =
  Alcotest.(check (result string string)) "ok ABC" (Ok "ABC")
    (Plate_check.validate_plate "abc");
  Alcotest.(check (result string string)) "trim+upper" (Ok "ZED99")
    (Plate_check.validate_plate "  zed99  ");
  Alcotest.(check bool) "rejects empty" true
    (Result.is_error (Plate_check.validate_plate ""));
  Alcotest.(check bool) "rejects too long" true
    (Result.is_error (Plate_check.validate_plate "ABCDEFGH"));
  Alcotest.(check bool) "rejects spaces" true
    (Result.is_error (Plate_check.validate_plate "AB CD"))

let test_variations_leet () =
  let v = Variations.leetspeak "OS" in
  Alcotest.(check bool) "contains OS" true (List.mem "OS" v);
  Alcotest.(check bool) "contains 0S" true (List.mem "0S" v);
  Alcotest.(check bool) "contains O5" true (List.mem "O5" v);
  Alcotest.(check bool) "contains 05" true (List.mem "05" v)

let test_variations_vowel_drop () =
  let v = Variations.vowel_drop "DAVE" in
  Alcotest.(check bool) "contains DAVE" true (List.mem "DAVE" v);
  Alcotest.(check bool) "contains DV" true (List.mem "DV" v);
  Alcotest.(check bool) "contains DVE" true (List.mem "DVE" v);
  Alcotest.(check bool) "contains DAV" true (List.mem "DAV" v)

let test_variations_pipeline () =
  let v = Variations.from_seed "DAVE" in
  Alcotest.(check bool) "non-empty" true (List.length v > 0);
  Alcotest.(check bool) "all valid length" true
    (List.for_all (fun s ->
         let n = String.length s in
         n >= 1 && n <= 7)
       v);
  Alcotest.(check bool) "all uppercase A-Z 0-9" true
    (List.for_all
       (String.for_all (fun c ->
            (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')))
       v);
  Alcotest.(check bool) "deduplicated" true
    (List.sort_uniq compare v = v);
  Alcotest.(check bool) "includes seed" true (List.mem "DAVE" v)

let test_variations_cap () =
  (* Cap should be respected even with very prolific seeds. *)
  let v = Variations.from_seed ~max_candidates:500 "AEIOUST" in
  Alcotest.(check bool) "respects cap" true (List.length v <= 500)

let test_variations_aggressive () =
  (* AHMED used to produce ~15 candidates; now should be far more. *)
  let v = Variations.from_seed "AHMED" in
  Alcotest.(check bool) "produces hundreds at minimum" true
    (List.length v >= 1000);
  Alcotest.(check bool) "all valid" true
    (List.for_all
       (fun s ->
         let n = String.length s in
         n >= 1 && n <= 7
         && String.for_all
              (fun c ->
                (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9'))
              s)
       v);
  Alcotest.(check bool) "deduplicated" true (List.sort_uniq compare v = v)

let test_cache_roundtrip () =
  let path = Filename.temp_file "plate-cache-" ".sqlite" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with _ -> ())
    (fun () ->
      let db = Cache.open_db path in
      Fun.protect
        ~finally:(fun () -> Cache.close db)
        (fun () ->
          let r =
            {
              Plate_check.plate = "DAVE";
              plate_type = 8;
              vehicle_type = 82;
              availability = Form_parser.Not_available;
              checked_at = Unix.time ();
            }
          in
          Cache.record db r;
          let got =
            Cache.lookup db ~plate:"DAVE" ~plate_type:8 ~vehicle_type:82 ()
          in
          Alcotest.(check bool) "found" true (Option.is_some got);
          let r' = Option.get got in
          Alcotest.(check string) "plate" "DAVE" r'.plate;
          (* TTL=0 forces a miss even on fresh entry *)
          let got_expired =
            Cache.lookup db ~ttl:0.0 ~plate:"DAVE" ~plate_type:8
              ~vehicle_type:82 ()
          in
          Alcotest.(check bool) "ttl miss" true (Option.is_none got_expired)))

let () =
  Alcotest.run "mo_plate_finder"
    [
      ( "form_parser",
        [
          Alcotest.test_case "initial" `Quick test_initial;
          Alcotest.test_case "after_type" `Quick test_after_type;
          Alcotest.test_case "after_vehicle" `Quick test_after_vehicle;
          Alcotest.test_case "after_view" `Quick test_after_view;
          Alcotest.test_case "after_check" `Quick test_after_check;
          Alcotest.test_case "hidden_only" `Quick test_hidden_only;
        ] );
      ( "plate_check",
        [ Alcotest.test_case "validate_plate" `Quick test_validate_plate ] );
      ( "variations",
        [
          Alcotest.test_case "leet" `Quick test_variations_leet;
          Alcotest.test_case "vowel_drop" `Quick test_variations_vowel_drop;
          Alcotest.test_case "pipeline" `Quick test_variations_pipeline;
          Alcotest.test_case "respects cap" `Quick test_variations_cap;
          Alcotest.test_case "aggressive" `Quick test_variations_aggressive;
        ] );
      ( "cache",
        [ Alcotest.test_case "roundtrip+ttl" `Quick test_cache_roundtrip ] );
    ]
