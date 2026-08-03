type t
(*@ mutable model i : integer *)

val create : int -> t
(*@ r = create n
    ensures r.i = n *)

val get : t -> int
(*@ n = get r
    pure
    ensures n = r.i *)
