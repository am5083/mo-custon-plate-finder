(** Generate plate-string candidates from a seed.

    Output is uppercase, deduplicated, and filtered to MO personalized rules:
    1-7 characters, only [A-Z0-9]. *)

val leetspeak : string -> string list
(** Substitute one or more vowels/letters with digit lookalikes. *)

val vowel_drop : string -> string list
(** Drop one or more vowels (single-, multi-, all-). *)

val truncate : string -> string list
(** Truncate from 1 char shorter down to 2 chars. *)

val pad : string -> string list
(** Append common digits/letters to fill remaining capacity. *)

val from_seed :
  ?max_length:int ->
  ?include_seed:bool ->
  ?strategies:[ `Leet | `Vowel_drop | `Truncate | `Pad ] list ->
  string ->
  string list
(** Pipeline all enabled strategies, normalize, dedupe, sort. *)
