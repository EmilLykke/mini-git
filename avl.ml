(* avl.ml *)
module type ORDERED = sig
  type t

  val compare : t -> t -> int (* negative: a < b, 0: equal, positive: a > b *)
end

module type MAP = sig
  type key
  type 'v t (* abstract *)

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

  (* keys whose value differs: (key, value in old, value in new), sorted by key.
     None means the key is missing on that side. *)
  val diff : old:'v t -> 'v t -> (key * 'v option * 'v option) list
end

module Make (K : ORDERED) : MAP with type key = K.t = struct
  type key = K.t

  type 'v tree_type =
    | Leaf
    | Node of {
        key : key; (* was int on our first version: now any ordered type *)
        value : 'v;
        height : int;
        left : 'v tree_type;
        right : 'v tree_type;
      }

  type 'v t = 'v tree_type (* the signature calls it t *)

  let empty = Leaf
  let is_empty = function Leaf -> true | Node _ -> false

  (*Returns a value*)
  let rec find_opt key tree =
    match tree with
    | Leaf -> None
    | Node n ->
        let c = K.compare key n.key in
        if c = 0 then Some n.value
        else if c < 0 then find_opt key n.left
        else find_opt key n.right

  (*Returns a node*)
  (* the node holding key k in tree, or Leaf *)
  let rec find_node k tree =
    match tree with
    | Leaf -> Leaf
    | Node n ->
        let c = K.compare k n.key in
        if c = 0 then tree
        else if c < 0 then find_node k n.left
        else find_node k n.right

  (* A node is shared iff old's node for the same key is the same block.
     A shared node means a shared subtree, so stop there. *)
  let rec fresh_nodes ~old tree =
    match tree with
    | Leaf -> 0
    | Node n ->
        if find_node n.key old == tree then 0
        else 1 + fresh_nodes ~old n.left + fresh_nodes ~old n.right

  let mem key tree = find_opt key tree <> None

  (* Same trick as fresh_nodes: a node that is physically shared with the
     other tree means the whole subtree is identical, so skip it. Only the
     nodes a commit actually created get looked at. *)
  let diff ~old tree =
    (* keys added or changed: walk new, compare against old *)
    let rec changed t acc =
      match t with
      | Leaf -> acc
      | Node n ->
          if find_node n.key old == t then acc
          else
            let acc = changed n.left acc in
            let acc =
              match find_opt n.key old with
              | Some v when v == n.value || v = n.value -> acc
              | before -> (n.key, before, Some n.value) :: acc
            in
            changed n.right acc
    in
    (* keys removed: walk old, keep keys new does not have *)
    let rec removed t acc =
      match t with
      | Leaf -> acc
      | Node n ->
          if find_node n.key tree == t then acc
          else
            let acc = removed n.left acc in
            let acc =
              if mem n.key tree then acc else (n.key, Some n.value, None) :: acc
            in
            removed n.right acc
    in
    changed tree (removed old [])
    |> List.sort (fun (a, _, _) (b, _, _) -> K.compare a b)

  let height = function Leaf -> 0 | Node n -> n.height

  (* key, value, left, right *)
  let new_node k v l r =
    Node
      {
        key = k;
        value = v;
        left = l;
        right = r;
        height = 1 + max (height l) (height r);
      }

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
        let above_lo =
          match lo with None -> true | Some l -> K.compare l n.key < 0
        in
        (* lo < n.key *)
        let below_hi =
          match hi with None -> true | Some h -> K.compare n.key h < 0
        in
        (* n.key < hi *)
        if heightLeft < 0 || heightRight < 0 then -1 (* a subtree is broken *)
        else if not (above_lo && below_hi) then -1
          (* check if left is less than key and right is more than key, if not then -1 *)
        else if abs (heightLeft - heightRight) > 1 then -1 (* not balanced *)
        else if n.height <> 1 + max heightLeft heightRight then -1
          (* stored height wrong *)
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
    | Node { left = Node x; key; value; right; _ } ->
        new_node x.key x.value x.left (new_node key value x.right right)
    | _ -> invalid_arg "rotate_right"

  (*      x                    y
       / \                  / \
      A   y      ==>       x   C
         / \              / \
        B   C            A   B          *)
  let rotate_left tree =
    match tree with
    | Node { left; key; value; right = Node y; _ } ->
        new_node y.key y.value (new_node key value left y.left) y.right
    | _ -> invalid_arg "rotate_left"

  (* key, value, left, right -- same order as new_node *)
  let rebalance k v l r =
    let heightLeft = height l and heightRight = height r in
    if heightLeft > heightRight + 1 then begin
      (* left too tall *)
      match l with
      | Node n when height n.left >= height n.right ->
          (* left heavy, left heavy -> do 1 right rotation *)
          rotate_right (new_node k v l r)
      | Node _ ->
          (* left heavy, right heavy -> do 1 left rot then 1 right *)
          rotate_right (new_node k v (rotate_left l) r)
      | Leaf -> assert false
    end
    else if heightRight > heightLeft + 1 then begin
      (* right too tall *)
      match r with
      | Node n when height n.right >= height n.left ->
          (* right heavy, right heavy -> do one left *)
          rotate_left (new_node k v l r)
      | Node _ ->
          (* right heavy, left heavy -> do 1 right rot then 1 left *)
          rotate_left (new_node k v l (rotate_right r))
      | Leaf -> assert false
    end
    else new_node k v l r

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
          if new_left == n.left then tree
          else rebalance n.key n.value new_left n.right
        else
          let new_right = add k v n.right in
          if new_right == n.right then tree
          else rebalance n.key n.value n.left new_right

  (*finds the minimal value in a tree*)
  let rec min_binding tree =
    match tree with
    | Leaf -> raise Not_found
    | Node { left = Leaf; key; value; _ } -> (key, value)
    | Node n -> min_binding n.left

  let rec remove_min tree =
    match tree with
    | Leaf -> invalid_arg "remove_min"
    | Node { left = Leaf; right; _ } -> right
    | Node n -> rebalance n.key n.value (remove_min n.left) n.right

  (* join two trees where every key in l < every key in r *)
  let merge l r =
    match (l, r) with
    | Leaf, t | t, Leaf -> t
    | _ ->
        let k, v = min_binding r in
        rebalance k v l (remove_min r)

  let rec remove k tree =
    match tree with
    | Leaf -> Leaf (* key absent: nothing changes *)
    | Node n ->
        let c = K.compare k n.key in
        if c = 0 then merge n.left n.right
        else if c < 0 then
          let new_left = remove k n.left in
          if new_left == n.left then tree
          else rebalance n.key n.value new_left n.right
        else
          let new_right = remove k n.right in
          if new_right == n.right then tree
          else rebalance n.key n.value n.left new_right

  let rec fold f tree acc =
    match tree with
    | Leaf -> acc
    | Node n -> fold f n.right (f n.key n.value (fold f n.left acc))
  (* in key order *)

  let cardinal tree = fold (fun _ _ c -> c + 1) tree 0

  (*Returns a sorted list*)
  let bindings tree = List.rev (fold (fun k v acc -> (k, v) :: acc) tree [])
end
