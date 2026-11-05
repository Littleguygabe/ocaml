

let slice l i k =
  let rec drop n = function
    | [] -> []
    | hd::tl as l' -> if n = 0 then l'
                      else drop (n-1) tl
  in let rec take n acc = function
    | [] -> acc
    | hd::tl -> if n = 0 then hd::acc
                else take (n-1) (hd::acc) tl     

  in
    List.rev (take (k-i) [] (drop i l))

let print_string_list ls =
  print_endline ("[" ^ String.concat "; " ls ^ "]")

let () =
  print_endline "Problem 18 - Extract a Slice From a List";
  let tl = slice ["a"; "b"; "c"; "d"; "e"; "f"; "g"; "h"; "i"; "j"] 2 6
    in print_string_list tl;
  print_endline "All Test Cases Finished!";
