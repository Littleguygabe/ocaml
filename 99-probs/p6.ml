

let rev list =
  let rec aux acc = function
    | [] -> acc
    | hd :: tl -> aux (hd :: acc) tl

  in aux [] list

let isPalindrome list =
  list = rev list
  
let () =
  print_endline "Problem 6 - Palindrome";
  assert (isPalindrome [1;2;3;2;1] = true);  
  assert (isPalindrome [1;2;3] = false);
  print_endline "All tests passed!";

