(* 'a means polymorphic*)
let rec last list : 'a option =
  match list with
  | [] -> None
  | [x] -> Some x
  | _ :: tl -> last tl


(* can use function instead so we dont have to define input/output type *)
let rec last' = function
  | [] -> None
  | [x] -> Some x
  | _ :: tl -> last tl



let () =
  print_endline "Problem 1 - last item in a list";
  assert (last [1;2;3;4] = Some 4);
  assert (last ["a"; "b"] = Some "b");
  assert (last [] = None);

  assert (last' [1;2;3;4] = Some 4);
  assert (last' ["a"; "b"] = Some "b");
  assert (last' [] = None);
  
  print_endline "All tests passed!"

