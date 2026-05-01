(** Generate plate-string candidates from a seed.

    Output is uppercase, deduplicated, and filtered to MO personalized rules:
    1-7 characters, only [A-Z0-9] (no spaces — each Let1..Let7 input is a
    single 1-character text box). *)

val leetspeak : string -> string list
(** Cartesian per-position substitution using the expanded leet table
    (vowels, S/T/B/G/Z/L plus digit↔letter visual lookalikes). *)

val homophone : string -> string list
(** Cartesian per-position substitution using sound/visual lookalikes
    (C↔K↔Q, V↔U↔F, Y↔I, X↔Z, etc.). *)

val vowel_drop : string -> string list
val truncate : string -> string list
val drop_any : string -> string list
(** Drop one character at any position. *)

val double_char : string -> string list
(** Double any one character: AB → AAB, ABB. *)

val swap_adjacent : string -> string list
(** Swap each adjacent pair: AB → BA, ABC → BAC, ACB. *)

val reverse : string -> string list
(** [s; reverse s] (one extra). *)

val pad_simple : string -> string list
(** Append common short suffixes: 1, 2, X, Z, MO, etc. *)

val suffix_alpha : string -> string list
(** Append every char in [A-Z0-9]. Length-bounded. *)

val prefix_alpha : string -> string list
(** Prepend every char in [A-Z0-9]. *)

val suffix_digits2 : string -> string list
(** Append 00..99. *)

val insert_alpha : string -> string list
(** Insert each [A-Z0-9] at every position. *)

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

val all_strategies : strategy list

val from_seed :
  ?max_length:int ->
  ?max_candidates:int ->
  ?include_seed:bool ->
  ?strategies:strategy list ->
  string ->
  string list
(** Wave-based pipeline: each strategy generates candidates from the current
    set; results accumulate in a dedup set, capped at [max_candidates]
    (default 20000). Output is sorted lexicographically. *)
