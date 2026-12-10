(*Main file*)

module IntMap = Avl.Make (Int) (* Int has compare : int ->int -> int *)

let m = IntMap.(empty |> add 3 "c" |> add 1 "a")
(*empty in this case is a leaf wuf*)

module PathMap = Avl.Make (Path)

type entry = Dir | File of string (* a directory, or a file's contents *)
type tree = entry PathMap.t

let rec is_prefix p q =
  match (p, q) with
  | [], _ -> true
  | x :: p', y :: q' -> x = y && is_prefix p' q'
  | _ -> false

let touch path tree =
  if PathMap.mem path tree then tree else PathMap.add path (File "") tree

let mkdir path tree = PathMap.add path Dir tree

(* path and everything under it *)
let rm path tree =
  PathMap.fold
    (fun key _ acc ->
      if is_prefix path key then PathMap.remove key acc else acc)
    tree tree

let mv src dst tree =
  let rebase key = dst @ List.filteri (fun i _ -> i >= List.length src) key in
  PathMap.fold
    (fun key node acc ->
      if is_prefix src key then
        PathMap.add (rebase key) node (PathMap.remove key acc)
      else acc)
    tree tree
