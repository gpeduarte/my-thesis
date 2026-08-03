type t = {
  mutable c : int list;
}

let create () = {c = []}
let add x q =
  q.c <- q.c @ [x]
let remove q =
  match q.c with
  | [] -> failwith "Queue is empty"
  | x :: xs ->
      q.c <- xs;
      x
let clear q =
  q.c <- []
let length q =
  List.length q.c
