type t
(*@ mutable model i : integer *)

(*@ function rec fact_logic (n: integer) : integer = if n <= 0 then 1 else n * fact_logic (n - 1) *)

val create : int -> t
(*@ t = create n
        ensures t.i = n *)

val routine : t -> int
(*@ r = routine n
        requires 0 <= n.i <= 20
        ensures r = fact_logic n.i *)

val routine2 : t -> int
(*@ r = routine2 n
        requires 0 <= n.i <= 20
        ensures r = fact_logic n.i *)
