type  t
(*@ mutable model view : int sequence *)

val create : unit ->  t
(*@ s = create ()
      ensures s.view = Sequence.empty *)

val size :  t -> int
(*@ n = size s
      ensures n = Sequence.length s.view *)

val is_empty :  t -> bool
(*@ b = is_empty s
      ensures b <-> s.view = Sequence.empty *)

val push : int ->  t -> unit
(*@ push x s
      modifies s
      ensures  s.view = Sequence.cons x (old s.view) *)

val pop :  t -> int
(*@ x = pop s
      requires s.view <> Sequence.empty
      modifies s
      ensures s.view = (old s.view)[1 ..]
      ensures x = (old s.view)[0] *)

val clear :  t -> unit
(*@ clear s
      modifies s
      ensures  s.view = Sequence.empty *)

val concat :  t ->  t -> unit
(*@ concat s1 s2
      modifies s1, s2
      ensures s1.view = (old s1.view ++ old s2.view)
      ensures s2.view = Sequence.empty *)
