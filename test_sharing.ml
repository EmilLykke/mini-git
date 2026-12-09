module M = Avl.Make (Int)

let () =
  Random.init 7;
  let start =
    List.fold_left (fun t k -> M.add k "v0" t) M.empty (List.init 1000 Fun.id)
  in
  let rec go i t fresh copies =
    if i = 1000 then (fresh, copies)
    else
      let t' = M.add (Random.int 1000) (string_of_int i) t in
      go (i + 1) t' (fresh + M.fresh_nodes ~old:t t') (copies + M.cardinal t')
  in
  let fresh, copies = go 0 start (M.cardinal start) (M.cardinal start) in
  Printf.printf "shared: %d nodes, full copies: %d nodes\n" fresh copies
