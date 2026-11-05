type 'a node =
  | One of 'a
  | Many of 'a node list


let flatten list =
  let rec aux ls acc =
    match ls with
    | [] -> acc
    | One v :: tl -> aux tl (v :: acc)
    | Many vs :: tl -> aux tl (aux vs acc) 
  in     
    List.rev(aux list [])


let () =
  print_endline "Problem 7 - Flatten a List";
  let out = flatten [One "a"; Many [One "b"; Many [One "c";One "d"]; One "e"]] in
  print_endline ("[" ^ String.concat "; " out ^ "]");
  assert (out = ["a";"b";"c";"d";"e"]);
  print_endline "All tests passed!";
