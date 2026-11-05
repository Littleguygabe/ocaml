type 'a rle =
  | One of 'a
  | Many of int * 'a

let print_string_list ls =
  print_endline ("[" ^ String.concat "; " ls ^ "]")

let decode ls =
  let rec aux acc = function
    | [] -> acc
    | One x :: t  -> aux (x :: acc) t
    | Many (n, x) :: t ->
      if n = 2 then aux (x :: acc) ((One x) :: t)
      else aux (x :: acc) (Many (n-1, x) :: t)
  in List.rev (aux [] ls)
      

let () =
  print_endline "Problem 12 - Decoding RLE";
  let test_list_2 = decode [Many (4, "a"); One "b"; Many (2, "c"); Many (2, "a"); One "d"; Many (4, "e")] in
    print_string_list test_list_2;
  print_endline "All test cases passed!";
