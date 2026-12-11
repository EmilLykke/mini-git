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

let write_file file message =
  (* Write message to file *)
  let oc = open_out file in
  (* create or truncate file, return channel *)
  Printf.fprintf oc "%s\n" message;
  (* write something *)
  close_out oc

(* We give full permission for now as test *)
let create_newdir path =
  if not (Sys.file_exists path) then Sys.mkdir path 0o777
  else print_string "folder already exists\n"

let touch path tree =
  if PathMap.mem path tree then tree
  else
    let _ = write_file (Path.to_string path) "" in
    PathMap.add path (File "") tree

let mkdir path tree =
  let _ = create_newdir (Path.to_string path) in
  PathMap.add path Dir tree

(*
Source - https://stackoverflow.com/a/56344603
Posted by ivg, modified by community. See post 'Timeline' for change history
Retrieved 2026-12-11, License - CC BY-SA 4.0
*)

let rec rmrf path =
  match Sys.is_directory path with
  | true ->
      Sys.readdir path
      |> Array.iter (fun name -> rmrf (Filename.concat path name));
      Sys.rmdir path
  | false -> Sys.remove path

(* path and everything under it *)
let rm path tree =
  let newTree =
    PathMap.fold
      (fun key _ acc ->
        if is_prefix path key then PathMap.remove key acc else acc)
      tree tree
  in
  rmrf (Path.to_string path);
  newTree

(* rename works for both files and folders *)
let move_on_disk src dst =
  if Sys.file_exists src then Sys.rename src dst
  else print_string "no such file or folder\n"

let mv src dst tree =
  let rebase key = dst @ List.filteri (fun i _ -> i >= List.length src) key in
  let newTree =
    PathMap.fold
      (fun key node acc ->
        if is_prefix src key then
          PathMap.add (rebase key) node (PathMap.remove key acc)
        else acc)
      tree tree
  in
  move_on_disk (Path.to_string src) (Path.to_string dst);
  newTree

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

(* add every parent folder of path as a Dir node:
   ["hej"; "med"; "nice.txt"] adds ["hej"] and ["hej"; "med"]
   
   Kinda like rebase, just the opposite way around*)
let rec add_parents prefix rest tree =
  match rest with
  | [] | [ _ ] -> tree (* last element is the file itself *)
  | d :: rest' ->
      let dir = prefix @ [ d ] in
      add_parents dir rest' (PathMap.add dir Dir tree)

let add_file path tree =
  add_parents [] path tree
  |> PathMap.add path (File (content (Path.to_string path)))

let cat path tree = PathMap.find_opt path tree

(* make the disk match target, starting from tree. Only the paths that differ
   are touched (found with the same diff as the diff command). *)
let restore target tree =
  let changes = PathMap.diff ~old:tree target in
  (* 1. delete what is gone, or what changes between folder and file.
        Reverse order so a folder's contents go before the folder. *)
  List.iter
    (fun (path, before, after) ->
      let p = Path.to_string path in
      match (before, after) with
      | Some _, None | Some Dir, Some (File _) | Some (File _), Some Dir ->
          if Sys.file_exists p then rmrf p
      | _ -> ())
    (List.rev changes);
  (* 2. create what is new or changed. Sorted order so a folder comes
        before the files in it. Files get exactly the saved content. *)
  List.iter
    (fun (path, _, after) ->
      let p = Path.to_string path in
      match after with
      | Some Dir -> if not (Sys.file_exists p) then Sys.mkdir p 0o777
      | Some (File s) ->
          Out_channel.with_open_bin p (fun oc -> output_string oc s)
      | None -> ())
    changes;
  target

(* walk back from c until we find the commit with this id *)
let rec find_commit id c =
  if c.id = id then Some c
  else match c.parent with None -> None | Some p -> find_commit id p

(* look on every branch, not just the current one *)
let find_any id r =
  Branches.fold
    (fun _ c found ->
      match found with Some _ -> found | None -> find_commit id c)
    r.branches None

let print_lines prefix text =
  String.split_on_char '\n' text
  |> List.filter (( <> ) "")
  |> List.iter (fun line -> print_endline ("    " ^ prefix ^ " " ^ line))

(* + added, - removed, ~ changed. Changed files show old then new lines. *)
let print_diff changes =
  if changes = [] then print_endline "no differences"
  else
    List.iter
      (fun (path, before, after) ->
        let p = Path.to_string path in
        let name = function Dir -> p ^ "/" | File _ -> p in
        match (before, after) with
        | None, Some e -> print_endline ("+ " ^ name e)
        | Some e, None -> print_endline ("- " ^ name e)
        | Some (File a), Some (File b) ->
            print_endline ("~ " ^ p);
            print_lines "-" a;
            print_lines "+" b
        | Some _, Some e -> print_endline ("~ " ^ name e)
        | None, None -> ())
      changes

let usage () =
  Printf.eprintf
    "usage: %s touch F | mkdir D | rm X | mv A B | write F TEXT | ls | log | \
     diff A B\n"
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
        | Some p -> run msg (restore p.tree) repo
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
            | Some c -> run msg (restore c.tree) repo
            | None ->
                print_endline ("no commit " ^ n);
                repo))
    | [ "diff"; a; b ] -> (
        match (int_of_string_opt a, int_of_string_opt b) with
        | Some ia, Some ib -> (
            match (find_any ia repo, find_any ib repo) with
            | Some ca, Some cb ->
                print_diff (PathMap.diff ~old:ca.tree cb.tree);
                repo
            | None, _ ->
                print_endline ("no commit " ^ a);
                repo
            | _, None ->
                print_endline ("no commit " ^ b);
                repo)
        | _ ->
            print_endline "usage: diff A B (two commit ids)";
            repo)
    | _ -> usage ()
  in
  save repo'
