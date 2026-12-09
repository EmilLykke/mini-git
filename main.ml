(*Main file*)

module IntMap = Avl.Make (Int) (* Int has compare : int ->
int -> int *)
let m = IntMap.(empty |> add 3 "c" |> add 1 "a")
