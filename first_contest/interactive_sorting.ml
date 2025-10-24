type sign = Greater | Smaller | Equal;;

let compare n1 n2 = 
  let () = Format.printf "? %s %s@." n1 n2 in 
  match read_line ()
  with
  | ">" -> Ok Greater
  | "<" -> Ok Smaller
  | "=" -> Ok Equal
  | _ -> Error "Invalid sign (not in set: ['<','>','='])";;

let arr_to_list arr =
  List.init ((Array.length arr)) (fun i -> arr.(i));;

let read_constraints =
  let line = read_line () in
  match String.split_on_char ' ' line
  with
  | [n1; n2] -> Ok (n1, n2)
  | _ -> Error "Invalid constraints"

(* not handled error smh *)
let validate (num1, num2) = (int_of_string num1, int_of_string num2)

let create_array n =
  if n < 1 || n > 26 then
    invalid_arg "Input must be between 1 and 26"
  else
    arr_to_list (Array.map Char.escaped (Array.init (n) (fun i -> Char.chr (Char.code 'A' + i))));;

let (let*) = Result.bind;;

let bubble_sort arr =
  let n = Array.length arr in
  for i = 0 to n - 2 do
    for j = 0 to n - i - 2 do
      match compare arr.(j) arr.(j+1)
      with
      | Ok (sign) -> (
         match sign
         with
         | Greater -> let tmp = arr.(j+1) in  
           arr.(j+1) <- arr.(j);
           arr.(j) <- tmp;
         | _ -> () 
        )
      | Error (smth) -> ()
    done
  done;;

let string_of_list lst =
  String.concat "," lst;;

let split lst =
  let n = List.length lst in
  if n < 2
  then Error ("List has less than 2 elements")
  else Ok (List.take (n/2) lst, List.drop (n/2) lst);;

let merge_sort lst =
  match split lst
  with
  | Ok (l1, l2) -> (
      
    )
  | Error msg -> (print_endline msg);;


let sort =
  let* constraints = read_constraints in
  let (n, q) = validate constraints in
  let items = create_array n in
  let () = merge_sort items in
  Ok ("dupa");; 
  (* Ok (String.concat "" (arr_to_list items)) *)

let () =
  match sort
  with
  | Ok answer -> Format.printf "! %s@." answer
  | Error msg -> print_endline msg
