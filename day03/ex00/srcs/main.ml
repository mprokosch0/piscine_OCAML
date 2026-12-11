let () =
  let lst = Color.all in
  List.iter (fun (x) -> print_string ((Color.toStringVerbose x) ^ " ")) lst;
  print_newline ();
  List.iter (fun (x) -> print_string ((Color.toString x) ^ " ")) lst;
  print_newline ()