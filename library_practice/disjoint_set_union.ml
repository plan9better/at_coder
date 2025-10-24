let parse_query q =
  match String.split_on_char ' ' q with 
  | [id; u; v] ->
    let id = int_of_string id in
    let u = int_of_string u in
    let v = int_of_string v in 
    (id, u, v)
  | _ -> failwith "invalid query"

type vertex = {
  mutable connections : int list;
}

(* vs is a list of vertex *)
let add_edge vs u v = 
  (* Printf.printf "adding an edge between %d and %d\n" u v; *)
  vs.(u).connections <- v :: vs.(u).connections; 
  (* Printf.printf "edges of %d are now: %s\n" u (String.concat " " (List.map string_of_int vs.(u).connections)); *)
  vs.(v).connections <- u :: vs.(v).connections;
    (* Printf.printf "edges of %d are now: %s\n" v (String.concat " " (List.map string_of_int vs.(v).connections)); *)
  vs;;

(* let are_connected vs u v = *)  
  (* let found = List.map (fun i -> check_neighbours u i) u.connections in *) 
  (* (List.length (List.filter (fun x -> x) found)) = 1 *)
let are_connected vs u v =
  (* Printf.printf "Checking if %d and %d are connected\n" u v; *)
  let q = Queue.create () in 
  let n = Array.length vs in
  let visited = Array.make n false in 
  Queue.add u q; 
  visited.(u) <- true; 
  let rec loop () =
    if Queue.is_empty q then false
    else (
      let x = Queue.take q in
      if x = v then true
      else (
        (* Printf.printf "%d is not equal to %d\n" x v; *)
        List.iter (
          fun n ->
            if not visited.(n)
            then (
              Queue.add n q;
              (* Printf.printf "Adding %d to queue\n" n; *)
              visited.(n) <- true)) vs.(x).connections;
              loop ())) in loop ();;

type query_result =
  | Connection of bool
  | Vertices of vertex array

let run_query vs id u v =
  match id with
  | 0 -> Vertices(add_edge vs u v)
  | 1 -> Connection(are_connected vs u v)
  | _ -> failwith "invalid query id"

let rec ask vs more =
  match more with
  | 0 -> vs
  | _ ->
    let (id, u, v) = parse_query @@ read_line () in 
    match run_query vs id u v with
    | Vertices v -> ask v (more - 1)
    | Connection b ->
      (* if b then Printf.printf "edges %d and %d are connected\n" u v; *) 
      print_endline (if b then "1" else "0");
      ask vs (more - 1);;


let go_ahead q n =
  let vs = Array.init q (fun _ -> {connections = []}) in 
  let _ = ask vs n in ();;


let () =
  let line = read_line () in
  let list = String.split_on_char ' ' line in
  match list with
  | [q; n] -> go_ahead (int_of_string q) (int_of_string n)
  | _ -> failwith "invalid input"
