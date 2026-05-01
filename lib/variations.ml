let max_plate = 7

let leet_table = function
  | 'A' -> [ '4' ]
  | 'E' -> [ '3' ]
  | 'I' -> [ '1' ]
  | 'O' -> [ '0' ]
  | 'S' -> [ '5' ]
  | 'T' -> [ '7' ]
  | 'B' -> [ '8' ]
  | 'G' -> [ '6' ]
  | 'Z' -> [ '2' ]
  | _ -> []

let is_vowel = function 'A' | 'E' | 'I' | 'O' | 'U' -> true | _ -> false

let normalize s =
  String.uppercase_ascii s
  |> String.to_seq
  |> Seq.filter (fun c ->
         (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9'))
  |> String.of_seq

let valid s =
  let n = String.length s in
  n >= 1 && n <= max_plate

(* Cartesian product of per-character substitutions: each char maps to a list of
   alternatives; produce all combinations. Cap at 256 to avoid combinatorial
   explosion for long seeds with many leet candidates. *)
let cartesian (alts : char list array) =
  let rec build idx acc =
    if idx = Array.length alts then [ List.rev acc ]
    else
      List.concat_map
        (fun c -> build (idx + 1) (c :: acc))
        alts.(idx)
  in
  build 0 [] |> List.map (fun cs -> String.init (List.length cs) (List.nth cs))

let leetspeak seed =
  let s = normalize seed in
  let alts =
    Array.init (String.length s) (fun i ->
        let c = s.[i] in
        c :: leet_table c)
  in
  let total =
    Array.fold_left (fun acc l -> acc * List.length l) 1 alts
  in
  if total > 256 then [ s ] else cartesian alts

let vowel_drop seed =
  let s = normalize seed in
  let n = String.length s in
  let buf = Buffer.create n in
  let result = ref [] in
  (* All non-empty subsets of vowel positions to drop. *)
  let vowel_positions =
    List.init n Fun.id |> List.filter (fun i -> is_vowel s.[i])
  in
  let n_vp = List.length vowel_positions in
  let limit = 1 lsl n_vp in
  for mask = 0 to limit - 1 do
    Buffer.clear buf;
    String.iteri
      (fun i c ->
        let drop =
          List.mapi (fun k p -> (k, p)) vowel_positions
          |> List.exists (fun (k, p) -> p = i && (mask lsr k) land 1 = 1)
        in
        if not drop then Buffer.add_char buf c)
      s;
    let candidate = Buffer.contents buf in
    if String.length candidate >= 1 then result := candidate :: !result
  done;
  !result

let truncate seed =
  let s = normalize seed in
  let n = String.length s in
  let rec loop i acc =
    if i < 2 then acc else loop (i - 1) (String.sub s 0 i :: acc)
  in
  loop (n - 1) []

let pad seed =
  let s = normalize seed in
  let n = String.length s in
  if n >= max_plate then [ s ]
  else
    let suffixes = [ ""; "1"; "2"; "X"; "Z"; "MO" ] in
    List.filter_map
      (fun suf ->
        let cand = s ^ suf in
        if String.length cand <= max_plate then Some cand else None)
      suffixes

let dedupe_sort xs =
  xs
  |> List.filter valid
  |> List.sort_uniq compare

let from_seed ?(max_length = max_plate) ?(include_seed = true)
    ?(strategies = [ `Leet; `Vowel_drop; `Truncate; `Pad ]) seed =
  let seed = normalize seed in
  let parts = List.concat_map (function
    | `Leet -> leetspeak seed
    | `Vowel_drop -> vowel_drop seed
    | `Truncate -> truncate seed
    | `Pad -> pad seed) strategies
  in
  let all = if include_seed then seed :: parts else parts in
  all
  |> List.filter (fun s -> String.length s <= max_length)
  |> dedupe_sort
