type 'a rle =
  | One of 'a
  | Many of int * 'a 
  
let encode ls =
  let rle_conv count x = if count = 1 then One x else Many (count, x) in
  let rec aux acc count = function
    | [] -> acc
    | [a] -> (rle_conv (count+1) a) :: acc
    | a :: (b :: _ as tl) ->
      if a = b then aux acc (count + 1) tl
      else aux ((rle_conv (count+1) a) :: acc) 0 tl
  in List.rev (aux [] 0 ls)
    



let () =
  print_endline "Problem 13 - Direct RLE";
  assert (encode ["a"; "a"; "a"; "a"; "b"; "c"; "c"; "a"; "a"; "d"; "e"; "e"; "e"; "e"] = [Many (4, "a"); One "b"; Many (2, "c"); Many (2, "a"); One "d"; Many (4, "e")]);
  print_endline "All test cases passed";
