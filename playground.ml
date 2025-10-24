let may_error item = 
  match item
  with
  | "hotdog" -> Ok "hotdog"
  | _ -> Error "not hotdog";;


let if_err_not_nil = function
  | Ok v -> v
  | Error msg ->
      prerr_endline ("Error: " ^ msg);
      exit 1;;

let (let*) = Result.bind;;

let () =(
  let valu = (may_error "pizza") in
  let final = if_err_not_nil valu in
  print_endline final);;
  
