

let rotate l i =
  let rec drop n = function
    | [] -> []
    | hd::tl as l' -> if n = 0 then l'
                      else drop (n-1) tl
  in let rec take n acc = function
    | [] -> acc
    | hd::tl -> if n = 0 then hd::acc
                else take (n-1) (hd::acc) tl     

  in
    (drop i l) @ List.rev (take (i-1) [] l)
   

let refinedRotate l i =
  let rec aux n acc = function
    | [] -> (List.rev acc,[])
    | hd::tl as l' -> if n = 0 then (List.rev acc,l')
                      else aux(n-1) (hd::acc) tl
  in
    let f, b = aux i [] l
  in b @ f 




let print_string_list ls =
  print_endline ("[" ^ String.concat "; " ls ^ "]")


let () =
  print_endline "P19 - Rotate a List N Places to the Left";
  let out = rotate ["a"; "b"; "c"; "d"; "e"; "f"; "g"; "h"] 3 in
  let out_refined = refinedRotate ["a"; "b"; "c"; "d"; "e"; "f"; "g"; "h"] 3 in
  print_string_list out;
  print_string_list out_refined;  
  print_endline "All tests finished!";


