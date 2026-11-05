
let rec remove n = function
  | [] -> []
  | h :: t -> if n = 0 then t else h :: remove (n-1) t 


let print_string_list ls =
  print_endline ("[" ^ String.concat "; " ls ^ "]")


let () =
  print_endline "P20 - Remove the K'th element from a list";

  let out = remove 1 ["a"; "b"; "c"; "d"] in
  print_string_list out;
  print_endline "All test cases finished";
