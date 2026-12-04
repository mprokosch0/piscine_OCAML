let rec fibonacci (n : int) =
  let rec loop (n : int) (a : int) (b : int) =
    if n = 0 then
      a
    else
      loop (n - 1) b (a + b) in

  if n < 0 then
    -1
  else
    loop n 0 1
  
let () =
  print_string (string_of_int (fibonacci (-42)) ^ "\n");
  print_string (string_of_int (fibonacci 1) ^ "\n");
  print_string (string_of_int (fibonacci 3) ^ "\n");
  print_string (string_of_int (fibonacci 6) ^ "\n")