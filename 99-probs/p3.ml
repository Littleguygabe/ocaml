

let rec getNth n = function
  | [] -> None
  | hd :: tl -> if n = 0 then Some hd else getNth (n-1) tl 




let () =
  print_endline "Problem 3 - Nth Element of a List";
  assert (getNth 1 [1;2;3;4] = Some 2);
  print_endline "All tests passed!";
