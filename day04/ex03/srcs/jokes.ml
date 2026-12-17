let main (argv : string array) =
  Random.self_init ();
  try
    let file = open_in argv.(1) in
    let array = ref [||] in
    try
      while true
      do
        let line = input_line file in
        array := Array.append !array [|line|]
      done
    with
    | End_of_file -> print_endline !array.(Random.int (Array.length !array))
  with
  | Sys_error err -> print_endline err
  | Invalid_argument err -> print_endline "Usage: ./prog <jokes file>, file must be non-empty"

let () =
  main Sys.argv