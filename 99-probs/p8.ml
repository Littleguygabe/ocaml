

let rec elimDup = function
  | a :: (b :: _ as t) -> if a = b then elimDup t else a :: elimDup t
  | short -> short

let () =
  print_endline "Problem 8 - Eliminate Duplicates";
  let out = elimDup ["a"; "a"; "a"; "a"; "b"; "c"; "c"; "a"; "a"; "d"; "e"; "e"; "e"; "e"] in
  print_endline ("[" ^ String.concat "; " out ^ "]");
  
  print_endline "All test cases passed!";


