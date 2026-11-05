
let rev list =
  let rec aux acc = function
    | [] -> acc
    | hd :: tl -> aux (hd :: acc) tl

  in aux [] list

  
let () =
  print_endline "Problem 5 - Reverse a List";
  assert (rev [1;2;3] = [3;2;1]);
  print_endline "All tests passed!";
