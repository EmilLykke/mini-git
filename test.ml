let stringList = 
  let folder = Sys.readdir "." in 
    Array.to_list folder;; 




(* Version 1 self made recurssion *)
(* let rec print_list = function 
  [] -> ()
  | first::rest -> print_string first ; print_string " " ; print_list rest;; *)
(* print_list stringList *)

(* Version 2 *)
let () = List.iter (fun element -> print_string (element ^ " ")) stringList;;
