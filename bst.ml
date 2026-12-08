
type 'v tree =
| Leaf
| Node of {
    key: int;
    value : 'v;
    left: 'v tree;
    right: 'v tree;
  }


let rec find_opt key tree =
  match tree with
  | Leaf -> None
  | Node n ->
  if key = n.key then Some n.value
  else if key < n.key then find_opt key n.left
  else find_opt key n.right


  (* create or update *)
let rec add k v tree =
  match tree with
  | Leaf -> Node { left = Leaf; key = k; value = v; right = Leaf }
  | Node n ->
    if k = n.key then Node { n with value = v }
    (* new node, old n.r shared *)
    else if k < n.key then Node { n with left = add k v n.left } 
    (* new node, old n.l shared *)
    else Node { n with right = add k v n.right } 



let t1 = add 3 "five" (add 2 "three" (add 1 "eight" Leaf))
let t2 = add 2 "three" (add 1 "eight" Leaf)
let t2 = add 4 "four" t1
(* find_opt 4 t1 = None, find_opt 4 t2 = Some "four" *)
(* the right subtree of t1 and t2 is the same block: a.r == b.r is true *)

(* match tree with
| Leaf -> 0
| Node (l, _, r) -> ... *)
