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
    ]
