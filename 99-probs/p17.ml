


let split l n =
  let rec aux acc i = function
    | [] -> List.rev acc, []
    | hd :: tl as l' -> if i = 0 then List.rev acc, l'
                        else aux (hd::acc) (i-1) tl
  in
    aux [] n l



let print_string_list ls =
  print_endline ("[" ^ String.concat "; " ls ^ "]")


let () =
  print_endline "Problem 17 - Split a list in 2 parts";

  print_endline "First Test Case:";

  let (fl, sl) = split ["a"; "b"; "c"; "d"; "e"; "f"; "g"; "h"; "i"; "j"] 10 in
    print_string_list fl;
    print_string_list sl;

  print_endline "Second Test Case:";

  let (fl, sl) = split ["a"; "b"; "c"; "d"; "e"; "f"; "g"; "h"; "i"; "j"] 3 in
    print_string_list fl;
    print_string_list sl;
  print_endline "All test cases Finished!";
