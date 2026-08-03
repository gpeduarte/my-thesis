type t = {
  mutable c : int list;
}
(*@ mutable model view : sequence *)

let create () = { c = [] }
let size s = List.length s.c
let is_empty s = s.c = []
let push x s = s.c <- x :: s.c
let pop s =
  match s.c with
  | [] -> invalid_arg "pop"
  | x :: xs -> s.c <- xs; x
let clear s = s.c <- []
let concat s1 s2 =
  s1.c <- s1.c @ s2.c;
  s2.c <- []
