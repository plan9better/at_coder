let toInt str =
  try Ok (int_of_string str)
  with Failure msg -> Error (Printf.sprintf "Failed to parse string to int: %s" msg)

let read_line2 line =
  match String.split_on_char ' ' line
  with
  | [] -> Error "Empty string"
  | [n1] -> Error "Only 1 number passed"
  | [n1; n2] -> Ok (n1, n2)
  | other -> Error (Printf.sprintf "Too many values. Expected 2, got %d\n" (List.length other));;

let ( >>= ) : ('a, 'e) result -> ('a -> ('b, 'e) result) -> ('b, 'e) result = Result.bind;;
let (let*) = Result.bind;;

let () =
  let l1 = read_line () in
  let l2 = read_line () in
  let l3 = read_line () in
  let final_result =
    let* n1 = toInt l1 in
    let* (l2n1, l2n2) = read_line2 l2 in
    Ok (int_of_string l2n1 + int_of_string l2n2 + n1)
  in


  match final_result (*n1 >>= fun ok1 -> read_line2 l2  >>= fun (l2n1, l2n2) -> Ok (int_of_string l2n1 + int_of_string l2n2 + ok1) with*)
  with 
  | Ok sum -> Printf.printf "%i %s\n%!" sum l3
  | Error msg -> Format.printf "Erra: %s@." msg
