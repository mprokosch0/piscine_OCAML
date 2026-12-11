let () =
  let lst = Value.all in
  List.iter (fun (x) -> print_string ((Value.toStringVerbose x) ^ " ")) lst;
  print_newline ();
  List.iter (fun (x) -> print_string ((Value.toString x) ^ " ")) lst;
  print_newline ();
  let elem = Value.T4 in
  print_endline ("elem = " ^ Value.toStringVerbose elem);
  print_endline ("prev elem = " ^ Value.toStringVerbose (Value.previous elem));
  print_endline ("prev prev elem = " ^ Value.toStringVerbose (Value.previous(Value.previous elem)));
  print_newline ()

let () = 
  let elem = Value.Queen in
  print_endline ("elem = " ^ Value.toStringVerbose elem);
  print_endline ("next elem = " ^ Value.toStringVerbose (Value.next elem));
  print_endline ("next next elem = " ^ Value.toStringVerbose (Value.next(Value.next elem)));
  print_endline ("next next next elem = " ^ Value.toStringVerbose (Value.next(Value.next(Value.next elem))))