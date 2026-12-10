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

module Branches = Avl.Make (String)

type commit = {
  id : int;
  tree : tree;
  parent : commit option;
  message : string;
}

type repo = { branches : commit Branches.t; head : string; next_id : int }

let current r = Option.get (Branches.find_opt r.head r.branches)

let run message cmd r =
  let c = current r in
  let tree' = cmd c.tree in
  if tree' == c.tree then r (* e.g. touch on an existing file *)
  else
    let c' = { id = r.next_id; tree = tree'; parent = Some c; message } in
    {
      r with
      branches = Branches.add r.head c' r.branches;
      next_id = r.next_id + 1;
    }

let rec log c =
  [ string_of_int c.id ^ ": " ]
  @ (c.message :: (match c.parent with None -> [] | Some p -> log p))

(* ---------------- CLI ---------------- *)
let init_repo () =
  let root =
    { id = 0; tree = PathMap.empty; parent = None; message = "init" }
  in
  {
    branches = Branches.add "main" root Branches.empty;
    head = "main";
    next_id = 1;
  }

(* ---- storing: the whole repo is one OCaml value, saved with Marshal ---- *)
let repo_file = ".minigit"

let save r =
  Out_channel.with_open_bin repo_file (fun oc -> Marshal.to_channel oc r [])

let load () =
  if Sys.file_exists repo_file then
    In_channel.with_open_bin repo_file (fun ic ->
        (Marshal.from_channel ic : repo))
  else init_repo ()

(* commandline wuuuhuuuu *)

let write path text tree = PathMap.add path (File text) tree
let content path = In_channel.with_open_text path In_channel.input_all

let add_file path tree =
  PathMap.add path (File (content (Path.to_string path))) tree

let cat path tree = PathMap.find_opt path tree

(* walk back from c until we find the commit with this id *)
let rec find_commit id c =
  if c.id = id then Some c
  else match c.parent with None -> None | Some p -> find_commit id p

let usage () =
  Printf.eprintf
    "usage: %s touch F | mkdir D | rm X | mv A B | write F TEXT | ls | log\n"
    Sys.argv.(0);
  exit 1

(* The program that runs *)
let () =
  let repo = load () in
  (* the words after the program name, e.g. ["touch"; "src/a.ml"] *)
  let args = List.tl (Array.to_list Sys.argv) in
  (* the commit message is the whole command line, e.g. "touch src/a.ml" *)
  let msg = String.concat " " args in
  let repo' =
    match args with
    | [ "add"; file ] -> run msg (add_file (Path.of_string file)) repo
    | [ "touch"; f ] -> run msg (touch (Path.of_string f)) repo
    | [ "mkdir"; d ] -> run msg (mkdir (Path.of_string d)) repo
    | [ "rm"; x ] -> run msg (rm (Path.of_string x)) repo
    | [ "mv"; a; b ] -> run msg (mv (Path.of_string a) (Path.of_string b)) repo
    | "write" :: f :: text ->
        run msg (write (Path.of_string f) (String.concat " " text)) repo
    | [ "ls" ] ->
        PathMap.fold
          (fun path entry () ->
            match entry with
            | Dir -> print_endline (Path.to_string path ^ "/")
            | File _ -> print_endline (Path.to_string path))
          (current repo).tree ();
        repo
    | [ "log" ] ->
        List.iter print_endline (log (current repo));
        repo
    | [ "cat"; c ] ->
        (match cat (Path.of_string c) (current repo).tree with
        | Some (File s) -> print_endline s
        | Some Dir -> print_endline (c ^ " is a directory")
        | None -> print_endline ("no such file: " ^ c));
        repo
    | [ "revert" ] -> (
        match (current repo).parent with
        | Some p -> run msg (fun _ -> p.tree) repo
        | None ->
            print_endline "nothing to revert";
            repo)
    | [ "revert"; n ] -> (
        match int_of_string_opt n with
        | None ->
            print_endline "usage: revert [commit id]";
            repo
        | Some id -> (
            match find_commit id (current repo) with
            | Some c -> run msg (fun _ -> c.tree) repo
            | None ->
                print_endline ("no commit " ^ n);
                repo))
    | _ -> usage ()
  in
  save repo'
