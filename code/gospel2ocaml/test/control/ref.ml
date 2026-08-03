type t = int ref

let create x = ref x
let get x = !x
