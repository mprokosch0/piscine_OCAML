let rec ackermann (m : int) (n : int) =
  if m < 0 || n < 0 then
    -1
  else if m == 0 then
    n + 1
  else if m > 0 && n == 0 then
    ackermann (m - 1) 1
  else
    ackermann (m - 1) (ackermann m (n - 1))
  
let () =
  print_string (string_of_int (ackermann (-1) 7) ^ "\n");
  print_string (string_of_int (ackermann 0 0) ^ "\n");
  print_string (string_of_int (ackermann 2 3) ^ "\n");
  print_string (string_of_int (ackermann 4 1) ^ "\n")
