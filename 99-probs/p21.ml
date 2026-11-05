

let rec insert_at s n = function
  | [] -> [] 
  | h :: t as l-> if n = 0 then s :: l else h :: insert_at s (n-1) t

let print_string_list ls =
  print_endline ("[" ^ String.concat "; " ls ^ "]")

let () =
  print_endline "P20 - Insert an element at a given position into a list";
  let out = insert_at "alfa" 1 ["a"; "b"; "c"; "d"]
  in print_string_list out;
  print_endline "All test cases ran!";
