let rec drawAll (deck : Deck.t) =
  let (card, deck) = Deck.drawCard deck in
  Printf.printf "Card drawed: %s\n" (Deck.Card.toStringVerbose card);
  drawAll deck

let () =
  Random.self_init ();
  let dck = Deck.newDeck () in
  List.iter (fun x -> Printf.printf "%s " x) (Deck.toStringList dck);
  print_newline ();
  List.iter (fun x -> Printf.printf "%s " x) (Deck.toStringListVerbose dck);
  print_newline ();
  drawAll dck
  