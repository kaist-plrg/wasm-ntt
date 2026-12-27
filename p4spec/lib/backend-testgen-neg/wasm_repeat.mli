(** Repeat-hit collection for the invocation phase.

    A dangling premise normally stops being a fuzzing target once it is hit.
    With repeat collection on, a premise stays a target after its first hit
    until [hits] more distinct stuck programs have been kept for it: the visit
    that hit it goes on, and each later fuel revisits it once. Repeat programs
    never change the campaign coverage. *)

type t

val create : hits:int -> t
(** [hits] is the number of repeat programs kept per premise; 0 turns
    collection off. *)

val hits : t -> int
val enabled : t -> bool

val record_first_hit :
  t -> iid:int -> fuel:int -> seeds:string list -> digest:string option -> unit
(** Remember the close-miss seeds of a premise at its first hit, before the
    campaign coverage replaces them by the artifact path. [digest] is the
    module of that first artifact, so that a repeat of it is not kept. Only
    the first call for an [iid] has an effect; empty [seeds] are ignored. *)

val tracked : t -> iid:int -> bool

val wants : t -> iid:int -> bool
(** Whether a hit premise should still be fuzzed. *)

val targets : t -> fuel:int -> (int * string list) list
(** The premises to revisit during [fuel]: those that {!wants} and were first
    hit in an earlier fuel, with their recorded seeds, in ascending iid
    order. *)

type admission = Admit | Duplicate | Quota | Untracked

val admission : t -> iid:int -> digest:string -> admission

val commit : t -> iid:int -> digest:string -> int
(** Count a kept repeat program; returns the number kept for [iid]. *)

val saved : t -> iid:int -> int
val total_saved : t -> int

val digest_of_module : Lang.Il.value -> string
(** Identity of a candidate module for duplicate detection: a digest of its
    printed structure, which carries no value ids. *)
