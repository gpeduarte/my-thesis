type t = int ref

let create n = ref n

let int_sqrt x =
      let count = ref 0 in
      let sum = ref 1 in
      while !sum <= !x do
      (*@ invariant !count >= 0
            invariant x >= sqr !count
            invariant !sum = sqr (!count + 1)
            variant   x - !count *)
      count := !count + 1;
      sum := !sum + ((2 * !count) + 1)
      done;
      !count
(*@ r = int_sqrt x
      requires x >= 0
      ensures  int_sqrt_spec x r *)
