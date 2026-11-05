

let rle list =
  let rec aux acc count = function
    | [] -> acc
    | [x] -> (count+1,x) :: acc
    | a :: (b :: _ as t) ->
      if a = b then aux acc (count+1) t
      else aux ((count+1,a) :: acc) 0 t
    in List.rev (aux [] 0 list) 

let () =
  print_endline "Problem 10 - RLE";
  assert (rle ["a"; "a"; "a"; "a"; "b"; "c"; "c"; "a"; "a"; "d"; "e"; "e"; "e"; "e"] = [(4, "a"); (1, "b"); (2, "c"); (2, "a"); (1, "d"); (4, "e")]);
  print_endline "All test cases passed";
