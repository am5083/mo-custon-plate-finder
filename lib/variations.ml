let max_plate = 7

let alpha_chars =
  let buf = Buffer.create 36 in
  for c = Char.code 'A' to Char.code 'Z' do
    Buffer.add_char buf (Char.chr c)
  done;
  for c = Char.code '0' to Char.code '9' do
    Buffer.add_char buf (Char.chr c)
  done;
  Buffer.contents buf

let normalize s =
  String.uppercase_ascii s
  |> String.to_seq
  |> Seq.filter (fun c -> (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9'))
  |> String.of_seq

let valid_len ~max_length s =
  let n = String.length s in
  n >= 1 && n <= max_length

(* ─── per-character substitution tables ───────────────────────────────── *)

let leet_alts = function
  | 'A' -> [ '4' ]
  | 'E' -> [ '3' ]
  | 'I' -> [ '1'; 'L' ]
  | 'O' -> [ '0'; 'Q' ]
  | 'S' -> [ '5'; 'Z' ]
  | 'T' -> [ '7' ]
  | 'B' -> [ '8' ]
  | 'G' -> [ '6'; '9' ]
  | 'Z' -> [ '2'; 'S' ]
  | 'L' -> [ '1'; 'I' ]
  | '0' -> [ 'O' ]
  | '1' -> [ 'I'; 'L' ]
  | '2' -> [ 'Z' ]
  | '3' -> [ 'E' ]
  | '4' -> [ 'A' ]
  | '5' -> [ 'S' ]
  | '6' -> [ 'G' ]
  | '7' -> [ 'T' ]
  | '8' -> [ 'B' ]
  | _ -> []

let homophone_alts = function
  | 'C' -> [ 'K'; 'S' ]
  | 'K' -> [ 'C'; 'Q' ]
  | 'Q' -> [ 'K'; 'C' ]
  | 'F' -> [ 'V'; 'P' ]
  | 'V' -> [ 'U'; 'F'; 'B' ]
  | 'U' -> [ 'V'; 'O' ]
  | 'Y' -> [ 'I'; 'J' ]
  | 'I' -> [ 'Y' ]
  | 'X' -> [ 'Z'; 'S' ]
  | 'P' -> [ 'B'; 'F' ]
  | 'B' -> [ 'V'; 'P' ]
  | 'M' -> [ 'N' ]
  | 'N' -> [ 'M' ]
  | _ -> []

let dedup_chars cs =
  List.fold_left
    (fun acc c -> if List.mem c acc then acc else c :: acc)
    [] cs
  |> List.rev

let cartesian_subst alts_of seed =
  let s = normalize seed in
  let alts =
    Array.init (String.length s) (fun i ->
        let c = s.[i] in
        dedup_chars (c :: alts_of c))
  in
  let total =
    Array.fold_left (fun acc l -> acc * List.length l) 1 alts
  in
  if total > 4096 then [ s ]
  else
    let rec build idx acc =
      if idx = Array.length alts then [ String.init (Array.length alts) (List.nth (List.rev acc)) ]
      else List.concat_map (fun c -> build (idx + 1) (c :: acc)) alts.(idx)
    in
    build 0 []

(* ─── strategies ──────────────────────────────────────────────────────── *)

let leetspeak seed = cartesian_subst leet_alts seed

let homophone seed = cartesian_subst homophone_alts seed

let is_vowel = function 'A' | 'E' | 'I' | 'O' | 'U' -> true | _ -> false

let vowel_drop seed =
  let s = normalize seed in
  let n = String.length s in
  let vowel_positions =
    List.init n Fun.id |> List.filter (fun i -> is_vowel s.[i])
  in
  let n_vp = List.length vowel_positions in
  if n_vp > 12 then [ s ]
  else
    let limit = 1 lsl n_vp in
    let acc = ref [] in
    for mask = 0 to limit - 1 do
      let buf = Buffer.create n in
      String.iteri
        (fun i c ->
          let drop =
            List.mapi (fun k p -> (k, p)) vowel_positions
            |> List.exists (fun (k, p) ->
                   p = i && (mask lsr k) land 1 = 1)
          in
          if not drop then Buffer.add_char buf c)
        s;
      let cand = Buffer.contents buf in
      if String.length cand >= 1 then acc := cand :: !acc
    done;
    !acc

let truncate seed =
  let s = normalize seed in
  let n = String.length s in
  let acc = ref [] in
  for i = 1 to n - 1 do
    acc := String.sub s 0 i :: !acc;
    acc := String.sub s (n - i) i :: !acc
  done;
  !acc

let drop_any seed =
  let s = normalize seed in
  let n = String.length s in
  if n <= 1 then []
  else
    List.init n (fun i ->
        String.sub s 0 i ^ String.sub s (i + 1) (n - i - 1))

let double_char seed =
  let s = normalize seed in
  let n = String.length s in
  if n >= max_plate then []
  else
    List.init n (fun i ->
        String.sub s 0 (i + 1) ^ String.make 1 s.[i]
        ^ String.sub s (i + 1) (n - i - 1))

let swap_adjacent seed =
  let s = normalize seed in
  let n = String.length s in
  if n < 2 then []
  else
    List.init (n - 1) (fun i ->
        let b = Bytes.of_string s in
        Bytes.set b i s.[i + 1];
        Bytes.set b (i + 1) s.[i];
        Bytes.to_string b)

let reverse seed =
  let s = normalize seed in
  let n = String.length s in
  [ String.init n (fun i -> s.[n - 1 - i]) ]

let pad_simple seed =
  let s = normalize seed in
  let suffixes = [ ""; "1"; "2"; "X"; "Z"; "MO"; "STL"; "KC"; "01"; "99" ] in
  List.filter_map
    (fun suf ->
      let cand = s ^ suf in
      if String.length cand <= max_plate then Some cand else None)
    suffixes

let suffix_alpha seed =
  let s = normalize seed in
  if String.length s >= max_plate then []
  else
    String.to_seq alpha_chars
    |> Seq.map (fun c -> s ^ String.make 1 c)
    |> List.of_seq

let prefix_alpha seed =
  let s = normalize seed in
  if String.length s >= max_plate then []
  else
    String.to_seq alpha_chars
    |> Seq.map (fun c -> String.make 1 c ^ s)
    |> List.of_seq

let suffix_digits2 seed =
  let s = normalize seed in
  if String.length s + 2 > max_plate then []
  else
    let acc = ref [] in
    for n = 0 to 99 do
      acc := Printf.sprintf "%s%02d" s n :: !acc
    done;
    !acc

let insert_alpha seed =
  let s = normalize seed in
  let n = String.length s in
  if n >= max_plate then []
  else
    let acc = ref [] in
    for i = 0 to n do
      String.iter
        (fun c ->
          let cand =
            String.sub s 0 i ^ String.make 1 c ^ String.sub s i (n - i)
          in
          acc := cand :: !acc)
        alpha_chars
    done;
    !acc

(* ─── pipeline ────────────────────────────────────────────────────────── *)

type strategy =
  [ `Leet
  | `Homophone
  | `Vowel_drop
  | `Truncate
  | `Drop_any
  | `Double
  | `Swap
  | `Reverse
  | `Pad
  | `Suffix_alpha
  | `Prefix_alpha
  | `Suffix_digits2
  | `Insert_alpha ]

let all_strategies : strategy list =
  [
    `Reverse;
    `Truncate;
    `Vowel_drop;
    `Drop_any;
    `Double;
    `Swap;
    `Pad;
    `Leet;
    `Homophone;
    `Suffix_alpha;
    `Prefix_alpha;
    `Insert_alpha;
    `Suffix_digits2;
  ]

let apply_strategy : strategy -> string -> string list = function
  | `Leet -> leetspeak
  | `Homophone -> homophone
  | `Vowel_drop -> vowel_drop
  | `Truncate -> truncate
  | `Drop_any -> drop_any
  | `Double -> double_char
  | `Swap -> swap_adjacent
  | `Reverse -> fun s -> reverse s
  | `Pad -> pad_simple
  | `Suffix_alpha -> suffix_alpha
  | `Prefix_alpha -> prefix_alpha
  | `Suffix_digits2 -> suffix_digits2
  | `Insert_alpha -> insert_alpha

(* Some strategies (Leet/Homophone/Insert_alpha/Suffix_digits2) are
   "expander" strategies that explode each input. We apply them only to a
   bounded sample of the current set to avoid 100k+ outputs. *)
let is_expander : strategy -> bool = function
  | `Leet | `Homophone | `Insert_alpha | `Suffix_alpha | `Prefix_alpha
  | `Suffix_digits2 ->
      true
  | _ -> false

let from_seed ?(max_length = max_plate) ?(max_candidates = 20000)
    ?(include_seed = true) ?(strategies = all_strategies) seed =
  let seed = normalize seed in
  let acc : (string, unit) Hashtbl.t = Hashtbl.create 1024 in
  let add s =
    if Hashtbl.length acc < max_candidates && valid_len ~max_length s then
      Hashtbl.replace acc s ()
  in
  if include_seed then add seed;
  let bases_snapshot () =
    Hashtbl.fold (fun k () l -> k :: l) acc []
  in
  List.iter
    (fun strat ->
      if Hashtbl.length acc >= max_candidates then ()
      else
        let bases = bases_snapshot () in
        let bases =
          if is_expander strat && List.length bases > 256 then
            (* Cap expander inputs to keep pipeline bounded. Take the
               first N (lexicographic-ish, since hashtbl iteration is
               unordered) — good enough for variety. *)
            let arr = Array.of_list bases in
            Array.sub arr 0 256 |> Array.to_list
          else bases
        in
        List.iter
          (fun b ->
            if Hashtbl.length acc < max_candidates then
              List.iter add (apply_strategy strat b))
          bases)
    strategies;
  Hashtbl.fold (fun k () l -> k :: l) acc [] |> List.sort compare
