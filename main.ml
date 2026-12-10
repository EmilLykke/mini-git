(*Main file*)

module IntMap = Avl.Make (Int) (* Int has compare : int ->int -> int *)

let m = IntMap.(empty |> add 3 "c" |> add 1 "a")
(*empty in this case is a leaf wuf*)

module PathMap = Avl.Make (Path)

type entry = Dir | File of string (* a directory, or a file's contents *)
type tree = entry PathMap.t
