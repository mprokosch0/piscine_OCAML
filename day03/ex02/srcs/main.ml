let () = 
  let test = Card.allSpades in
  List.iter (fun (x) -> print_string ((Card.toString x) ^ " ")) test;
  print_newline ();
  let test = Card.allHearts in
  List.iter (fun (x) -> print_string ((Card.toString x) ^ " ")) test;
  print_newline ();
  let test = Card.allDiamonds in
  List.iter (fun (x) -> print_string ((Card.toString x) ^ " ")) test;
  print_newline ();
  let test = Card.allClubs in
  List.iter (fun (x) -> print_string ((Card.toStringVerbose x) ^ " ")) test;
  print_newline ();
  let test = Card.all in
  List.iter (fun (x) -> print_string ((Card.toString x) ^ " ")) test;
  print_newline ();
  let a = Card.newCard Card.Value.T10 Card.Color.Club in
  let b = Card.newCard Card.Value.T2 Card.Color.Club in
  Printf.printf "Card a is %s\n" (Card.toStringVerbose a);
  Printf.printf "Card b is %s\n" (Card.toStringVerbose b);
  Printf.printf "mine = %d, Pervasive = %d\n" (Card.compare a b) (Stdlib.compare 9 1);
  Printf.printf "max = %s\n" (Card.toStringVerbose (Card.max a b));
  Printf.printf "min = %s\n" (Card.toStringVerbose (Card.min a b));
  Printf.printf "best card = %s\n" (Card.toStringVerbose (Card.best Card.allDiamonds));
  Printf.printf "is card a of Spade = %s\n" (string_of_bool (Card.isOf a Card.Color.Spade));
  Printf.printf "is card a of Club = %s\n" (string_of_bool (Card.isOf a Card.Color.Club));
  Printf.printf "is card b of Spade = %s\n" (string_of_bool (Card.isSpade b));
  Printf.printf "is card b of Heart = %s\n" (string_of_bool (Card.isHeart b));
  Printf.printf "is card b of Diamond = %s\n" (string_of_bool (Card.isDiamond b));
  Printf.printf "is card b of Club = %s\n" (string_of_bool (Card.isClub b));
  let res = Card.best [] in
  print_endline (Card.toStringVerbose res)