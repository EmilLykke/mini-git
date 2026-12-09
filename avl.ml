  (* avl.ml *)
module type ORDERED = sig
  type t
  val compare : t -> t -> int (* negative: a < b, 0: equal, positive: a > b *)
  end
  module type MAP = sig
  type key
  type 'v t   (* abstract *)
  val empty : 'v t
  val is_empty : 'v t -> bool
  val add : key -> 'v -> 'v t -> 'v t
  val find_opt : key -> 'v t -> 'v option
  val mem : key -> 'v t -> bool
  val remove : key -> 'v t -> 'v t
  val cardinal : 'v t -> int
  val bindings : 'v t -> (key * 'v) list (* sorted by key *)
  val fold : (key -> 'v -> 'a -> 'a) -> 'v t -> 'a -> 'a

  (* for tests and the report *)
  val invariant : 'v t -> bool
  val height : 'v t -> int
  val fresh_nodes : old:'v t -> 'v t -> int
end

module Make (K : ORDERED) : MAP with type key = K.t = struct
  type key = K.t

  type 'v tree_type =
    | Leaf
    | Node of {
      key : key; (* was int: now any ordered type *)
      value : 'v;
      height : int;
      left : 'v tree_type;
      right : 'v tree_type;
    }

  type 'v t = 'v tree_type (* the signature calls it t *)

  let empty = Leaf
  let is_empty = function Leaf -> true | Node _ -> false


  
let rec find_opt key tree =
  match tree with
  | Leaf -> None
  | Node n ->
  let c = K.compare key n.key in
  if c = 0 then Some n.value
  else if c < 0 then find_opt key n.left
  else find_opt key n.right

let mem key tree = find_opt key tree <> None


let height = function Leaf -> 0 | Node n -> n.height

(* key, value, left, right *)
let new_node k v l r = Node {key=k; value=v; left=l; right=r; height=1+max (height l) (height r) }

(* correct heights, balance in -1..1, keys strictly increasing *)
(* returns the real height if t is a valid AVL tree, or -1 if it is broken *)
(* lo and hi are key options: None means "no bound on this side".
   min_int/max_int only exist for ints, so a generic key needs options instead *)
let rec check lo hi tree =
  match tree with
  | Leaf -> 0
  | Node n ->
    let heightLeft = check lo (Some n.key) n.left in
    let heightRight = check (Some n.key) hi n.right in
    let above_lo = match lo with None -> true | Some l -> K.compare l n.key < 0 in   (* lo < n.key *)
    let below_hi = match hi with None -> true | Some h -> K.compare n.key h < 0 in   (* n.key < hi *)
    if heightLeft < 0 || heightRight < 0 then -1                       (* a subtree is broken *)
    else if not (above_lo && below_hi) then -1        (* check if left is less than key and right is more than key, if not then -1 *)
    else if abs (heightLeft - heightRight) > 1 then -1                 (* not balanced *)
    else if n.height <> 1 + max heightLeft heightRight then -1              (* stored height wrong *)
    else n.height

(* start with no bounds on either side *)
let invariant tree = check None None tree >= 0



(*        y                x
         / \              / \
        x   C    ==>     A   y
       / \                  / \
      A   B                B   C        *)
let rotate_right tree = 
  match tree with
  | Node { left = Node x; key; value; right; _ } -> new_node x.key x.value x.left (new_node key value x.right right)
  | _ -> invalid_arg "rotate_right"

(*      x                    y
       / \                  / \
      A   y      ==>       x   C
         / \              / \
        B   C            A   B          *)
let rotate_left tree = 
  match tree with
  | Node { left; key; value; right = Node y; _ } -> new_node y.key y.value (new_node key value left y.left) y.right
  | _ -> invalid_arg "rotate_left"



(* key, value, left, right -- same order as new_node *)
let rebalance k v l r =
  let heightLeft = height l and heightRight = height r in
  if heightLeft > heightRight + 1 then begin                          (* left too tall *)
    match l with
    | Node n when height n.left >= height n.right -> (* left heavy, left heavy -> do 1 right rotation *)
      rotate_right (new_node k v l r)
    | Node _ ->                                      (* left heavy, right heavy -> do 1 left rot then 1 right *)
      rotate_right (new_node k v (rotate_left l) r)
    | Leaf -> assert false
  end else if heightRight > heightLeft + 1 then begin                 (* right too tall *)
    match r with
    | Node n when height n.right >= height n.left -> (* right heavy, right heavy -> do one left *)
      rotate_left (new_node k v l r)
    | Node _ ->                                      (* right heavy, left heavy -> do 1 right rot then 1 left *)
      rotate_left (new_node k v l (rotate_right r))
    | Leaf -> assert false
  end else new_node k v l r

let rec add k v tree =
  match tree with
  | Leaf -> new_node k v Leaf Leaf
  | Node n ->
  let c = K.compare k n.key in
  if c = 0 then
    if n.value == v then tree (* same value: share the node *)
    else new_node k v n.left n.right
  else if c < 0 then
    let new_left = add k v n.left in
    if new_left == n.left then tree else rebalance n.key n.value new_left n.right
  else
    let new_right = add k v n.right in
    if new_right == n.right then tree else rebalance n.key n.value n.left new_right


  
(*finds the minimal value in a tree*)
let rec min_binding tree = match tree with
  | Leaf -> raise Not_found
  | Node { left = Leaf; key; value; _ } -> (key, value)
  | Node n -> min_binding n.left


let rec remove_min tree = match tree with
  | Leaf -> invalid_arg "remove_min"
  | Node { left = Leaf; right; _ } -> right
  | Node n -> rebalance n.key n.value (remove_min n.left) n.right


(* join two trees where every key in l < every key in r *)
let merge l r = match l, r with
  | Leaf, t | t, Leaf -> t
  | _ -> let (k, v) = min_binding r in 
    rebalance k v l (remove_min r)


let rec remove k tree = match tree with
  | Leaf -> Leaf (* key absent: nothing changes *)
  | Node n ->
    let c = K.compare k n.key in
    if c = 0 then merge n.left n.right
    else if c < 0 then
      let new_left = remove k n.left in
      if new_left == n.left then tree else rebalance n.key n.value new_left n.right
    else
      let new_right = remove k n.right in
      if new_right == n.right then tree else rebalance n.key n.value n.left new_right



let rec fold f tree acc = match tree with
  | Leaf -> acc
  | Node n -> fold f n.right (f n.key n.value (fold f n.left acc)) (* in key order *)

let cardinal tree = fold (fun _ _ c -> c + 1) tree 0

let bindings tree = List.rev (fold (fun k v acc -> (k, v) :: acc) tree [])

(* is this exact node (same memory block, ==) somewhere in old? search old by its key *)
let rec shared node old =
  match node, old with
  | Node n, Node o ->
    if node == old then true
    else
      let c = K.compare n.key o.key in
      if c = 0 then false
      else if c < 0 then shared node o.left
      else shared node o.right
  | _ -> false

(* number of nodes in tree that were newly allocated, i.e. not shared with old.
   if a node is shared, its whole subtree is shared too, so we stop there *)
let rec fresh_nodes ~old tree =
  match tree with
  | Leaf -> 0
  | Node n ->
    if shared tree old then 0
    else 1 + fresh_nodes ~old n.left + fresh_nodes ~old n.right

end


(* Test with print *)
module IntMap = Make (Int)

let () =
  let t = List.fold_left (fun t k -> IntMap.add k "x" t) IntMap.empty (List.init 1000 Fun.id) in
  Printf.printf "Valid tree: %b, height: %d\n" (IntMap.invariant t) (IntMap.height t);
  Printf.printf "Cardinality: %d, height: %d\n" (IntMap.cardinal t) (IntMap.height t);
  let t2 = IntMap.add 1000 "y" t in
  Printf.printf "Fresh nodes after one add: %d\n" (IntMap.fresh_nodes ~old:t t2);
  let t3 = IntMap.remove 500 t in
  Printf.printf "After remove: valid %b, mem 500 = %b, cardinal %d\n"
    (IntMap.invariant t3) (IntMap.mem 500 t3) (IntMap.cardinal t3)

(* any ordered type works now, e.g. strings *)
module StringMap = Make (String)

let () =
  let t = List.fold_left (fun t k -> StringMap.add k (String.length k) t) StringMap.empty
      [ "pear"; "apple"; "fig"; "banana"; "kiwi" ] in
  Printf.printf "String keys valid: %b, bindings: %s\n" (StringMap.invariant t)
    (String.concat ", " (List.map fst (StringMap.bindings t)))
