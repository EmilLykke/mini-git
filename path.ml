type t = string list (* ["src"; "main.ml"] = src/main.ml *)

let compare = List.compare String.compare

(* ["src"; "main.ml"] <-- src/main.ml  (og ingen empty stings)*)
let of_string s = String.split_on_char '/' s |> List.filter (( <> ) "")

(* ["src"; "main.ml"] --> src/main.ml *)
let to_string p = String.concat "/" p
