let encode (lst : 'a list) =
  let rev (lst : (int * 'a) list) =
    let rec loop (res : (int * 'a) list) (lst : (int * 'a) list) =
      match lst with
      | [] -> res
      | a :: r -> loop (a :: res) r in
    loop [] lst in
  
  let rec count (sum : int) (c : 'a) (lst : 'a list) (res : (int * 'a) list) =
    match lst with
    | [] -> ((sum, c) :: res)
    | a :: r when a = c -> count (sum + 1) c r res
    | a :: r -> count 1 a r ((sum, c) :: res) in

  match lst with
  | [] -> []
  | a :: r -> rev (count 1 a r [])

let () =
  List.iter (fun (n, x) -> Printf.printf "(%d, %c) " n x)
    (encode ['a'; 'a'; 'a'; 'b'; 'c'; 'c'; 'd']);
  print_newline ();
  List.iter (fun (n, x) -> Printf.printf "(%d, %c) " n x)
    (encode []);
  print_newline ();
  List.iter (fun (n, x) -> Printf.printf "(%d, %c) " n x)
    (encode ['a'; 'b'; 'a'; 'a'; 'c'; 'c'; 'd'; 'd']);
  print_newline ()