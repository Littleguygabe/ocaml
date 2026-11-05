let print_string_list ls =
  print_endline ("[" ^ String.concat "; " ls ^ "]")

let replicate ls n =
  let rec dup x n' acc =
    match n' with
    | 0 -> acc
    | _ -> dup x (n' - 1) (x :: acc)
  in let rec aux ls acc =
    match ls with
    | [] -> acc
    | (h :: tl) -> aux tl (dup h n acc)
  in List.rev (aux ls [])

  
let print_string_list ls =  
  print_endline ("[" ^ String.concat "; " ls ^ "]")

let () =
  print_endline "P15 - Replicate the elements of a list a given number of times";
  let out = replicate ["x"] 5 in
    print_string_list out;
  print_endline "All test cases ran"

