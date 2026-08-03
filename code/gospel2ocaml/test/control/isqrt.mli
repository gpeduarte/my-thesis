type t
(*@ mutable model i : integer *)

val create : int -> t
(*@ t = create n
      ensures t.i = n *)

val int_sqrt : t -> int
(*@ r = int_sqrt n
      requires n.i >= 0
      ensures r * r <= n.i && (r + 1) * (r + 1) > n.i *)
