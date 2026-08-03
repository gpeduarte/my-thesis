type t
(*@ mutable model i : integer *)

(*@ function rec fact_logic (n: integer) : integer = if n <= 0 then 1 else n * fact_logic (n - 1) *)

val create : int -> t
(*@ t = create n
      ensures t.i = n *)

val fact : t -> int
(*@ r = fact a
      requires a.i >= 0 && a.i <= 20
      ensures r = fact_logic a.i *)

val fact_imp : t -> int
(*@ r = fact_imp a
      requires 0 <= a.i <= 20
      ensures r = fact_logic a.i *)
