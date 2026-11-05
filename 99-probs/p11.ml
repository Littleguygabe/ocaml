type 'a rle =
  | One of 'a
  | Many of int * 'a


let encode list =
  let create_tuple elmnt cnt =
    if cnt = 1 then One elmnt
    else Many (cnt, elmnt) in
  let rec aux acc count = function
    | [] -> acc
    | [x] -> (create_tuple x (count+1)) :: acc
    | a :: (b :: _ as t) ->
      if a = b then aux acc (count+1) t
      else aux ((create_tuple a (count+1)) :: acc) 0 t
  in
    List.rev (aux [] 0 list)
    

let () =
  print_endline "Problem 11 - Modified RLE";
  assert (encode ["a"; "a"; "a"; "a"; "b"; "c"; "c"; "a"; "a"; "d"; "e"; "e"; "e"; "e"] = [Many (4, "a"); One "b"; Many (2, "c"); Many (2, "a"); One "d"; Many (4, "e")]);
  print_endline "All test cases passed";
