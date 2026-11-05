


let rec length = function
  | [] -> 0
  | hd :: tl -> 1 + (length tl)




let () =
  print_endline "Problem 4 - Length of a List";
  assert (length [1;2;3;4] = 4);
  assert (length [] = 0);
  print_endline "All tests passed!";
