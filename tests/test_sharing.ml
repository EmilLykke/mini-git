module IntMap = Avl.Make (Int)

let () =
  (* set seed*)
  Random.init 42;
  let start =
    List.fold_left
      (fun t k -> IntMap.add k "generic_value" t)
      IntMap.empty (List.init 1000 Fun.id)
  in
  let rec go i t fresh copies =
    if i = 1000 then (fresh, copies)
    else
      let t' = IntMap.add (Random.int 1000) (string_of_int i) t in
      go (i + 1) t'
        (fresh + IntMap.fresh_nodes ~old:t t')
        (copies + IntMap.cardinal t')
  in
  let fresh, copies =
    go 0 start (IntMap.cardinal start) (IntMap.cardinal start)
  in
  Printf.printf "shared: %d nodes, full copies: %d nodes\n" fresh copies
