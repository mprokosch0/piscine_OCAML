let crossover (lst1 : 'a list) (lst2 : 'a list) =
  let rev (lst : 'a list) =
    let rec loop (res : 'a list) (lst : 'a list) =
      match lst with
      | [] -> res
      | a :: r -> loop (a :: res) r in
    loop [] lst in

  let rec pick2 (c : 'a) (lst2 : 'a list) =
    match lst2 with
    | [] -> false
    | a :: r when a = c -> true
    | a :: r ->  pick2 c r in

  let rec pick1 (res : 'a list) (lst1 : 'a list) =
    match lst1 with
    | [] -> rev res
    | a :: r when (pick2 a lst2) -> pick1 (a :: res) r
    | a :: r -> pick1 res r in
  
  pick1 [] lst1

let () =
  List.iter (fun x -> print_int x; print_char ' ')
    (crossover [1; 2; 3; 4; 5; 6] [1; 3; 5; 7; 9;]);
  print_newline ();
  List.iter (fun x -> print_int x; print_char ' ')
    (crossover [] [1; 3; 5; 7; 9;]);
  print_newline ();
  List.iter (fun x -> print_int x; print_char ' ')
    (crossover [1; 2; 3; 4; 5; 6] []);
  print_newline ();
  List.iter (fun x -> print_char x; print_char ' ')
    (crossover ['a'; 'm'; 'o'; 'n'; 'g'; 'u'; 's'] ['m'; 'g'; 'y'; 'h'; 's'; 'n'; 'z']);
  print_newline ()