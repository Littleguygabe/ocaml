

let rec last2 = function
  | [] -> None
  | [x] -> None
  | [sl;l] -> Some (sl, l)
  | _ :: tl -> last2 tl




let () =
  print_endline "Problem 2 - Last 2 Elements of a List";
  assert (last2 [1;2;3;4] = Some (3, 4));
  print_endline "All tests passed!";
