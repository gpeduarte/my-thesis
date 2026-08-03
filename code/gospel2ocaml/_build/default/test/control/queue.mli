type t
(*@ mutable model contents : int sequence *)

val create : unit -> t
(*@ t = create ()
    ensures t.contents = Sequence.empty *)

val add : int -> t -> unit
(*@ add v t
    modifies t.contents
    ensures t.contents = Sequence.snoc (old t.contents) v *)

val remove : t -> int
(*@ v = remove t
    requires Sequence.length t.contents > 0
    modifies t.contents
    ensures t.contents = match Sequence.length (old t.contents) with
        | 0 -> Sequence.empty
        | _ -> Sequence.tl (old t.contents)
    ensures v = Sequence.hd (old t.contents)
    ensures old t.contents <> Sequence.empty *)

val clear : t -> unit
(*@ clear t
    modifies t.contents
    ensures t.contents = Sequence.empty *)

val length : t -> int
(*@ l = length t
    ensures l = Sequence.length t.contents *)
