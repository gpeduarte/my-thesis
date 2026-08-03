type t = int ref

let create n = ref n

let c = ref 0

let routine n =
  incr c;
  let r = ref 0 in
  let u = ref 1 in
  while !r < !n do
    (*@ invariant 0 <= !r <= n /\ !u = fact !r
        variant   n - !r *)
    let s = ref 1 in
    let v = !u in
    while !s <= !r do
      (*@ invariant 1 <= !s <= !r + 1 /\ !u = !s * fact !r
          variant   !r - !s *)
      u := !u + v;
      s := !s + 1
    done;
    r := !r + 1
  done;
  !u
(*@ r = routine n
      requires n >= 0
      ensures  r = fact n *)

let routine2 n =
  incr c;
  let u = ref 1 in
  let un = ref 0 in
  for r = 0 to !n - 1 do
    (*@ invariant !u = fact r *)
    let v = !u in
    for s = 1 to r do
      (*@ invariant !u = s * fact r *)
      u := !u + v;
      un := s
    done
  done;
  !u
(*@ r = routine2 n
      requires n >= 0
      ensures  r = fact n *)
