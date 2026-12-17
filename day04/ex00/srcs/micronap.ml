let my_sleep () =
  Unix.sleep 1

let main (argv : string array) =
  try
    let sec = int_of_string argv.(1) in
    for _ = 1 to sec do
      my_sleep ();
    done
  with
    | Failure _ -> print_endline "Error: input isn't a number"
    | Invalid_argument _ -> print_endline "Usage: ./prog <second to sleep>"
    | _ -> print_endline "Error: Unix module raised an error"

let () =
  main Sys.argv
