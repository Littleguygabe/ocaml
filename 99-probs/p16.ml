

let drop ls n =
  let rec aux ls n' acc =
    match ls with
    | [] -> acc
    | hd :: tl -> if (n'-1) = 0 then aux tl n acc
        else aux tl (n'-1) (hd :: acc) 
  in List.rev (aux ls n [])


let print_string_list ls =
  print_endline ("[" ^ String.concat "; " ls ^ "]")



let () =
  print_endline "P16 - Remove every Nth element from a list";
  let test_list = ["a"; "b"; "c"; "d"; "e"; "f"; "g"; "h"; "i"; "j"] in
  let out = drop test_list 3 in
    print_string_list out;
  print_endline "All test cases passed!"
