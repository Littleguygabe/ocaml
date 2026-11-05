

let duplicate ls =
  let rec aux acc = function
    | [] -> acc
    | hd :: tl -> aux (hd :: hd :: acc) tl
  in List.rev (aux [] ls)

let print_string_list ls =
  print_endline ("[" ^ String.concat "; " ls ^ "]")

let () =
  print_endline "P14 - Duplicate elements of a list";
  let out = duplicate ["a";"b";"c";"c";"d"] in
    print_string_list out;  
