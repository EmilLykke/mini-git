(* Test file *)
module IntMap = Avl.Make (Int)

let model_add k v m = (k, v) :: List.remove_assoc k m |> List.sort compare
let model_remove k m = List.remove_assoc k m

type op = Add of int * string | Remove of int

let random_op () =
  let k = Random.int 50 in
  (* small key range => many collisions
*)
  if Random.int 3 = 0 then Remove k else Add (k, string_of_int (Random.int 1000))

let apply_tree t = function
  | Add (k, v) -> IntMap.add k v t
  | Remove k -> IntMap.remove k t

let apply_model m = function
  | Add (k, v) -> model_add k v m
  | Remove k -> model_remove k m

(* Check Ross_notes for python explanation if this is hard to understand*)
let check_sequence len =
  let ops = List.init len (fun _ -> random_op ()) in
  let _, _, versions =
    List.fold_left
      (fun (t, m, versions) op ->
        let t' = apply_tree t op and m' = apply_model m op in
        assert (IntMap.invariant t');
        assert (IntMap.bindings t' = m');
        (match op with
        | Add (k, v) -> assert (IntMap.find_opt k t' = Some v)
        | Remove k -> assert (IntMap.find_opt k t' = None));
        (t', m', (t', m') :: versions))
      (IntMap.empty, [], []) ops
  in
  (* persistence check: old versions never changed *)
  List.iter (fun (t, m) -> assert (IntMap.bindings t = m)) versions

let () =
  (* fixed seed so that failures are reproducible *)
  Random.init 42;
  for _ = 1 to 1000 do
    check_sequence 200
  done;
  print_endline "1000 random sequences of 200 operations: all laws hold"
