let rec tak (x : int) (y : int) (z : int) =
  if y < x then
    tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)
  else
    z

let () =
  print_string (string_of_int (tak 1 2 3) ^ "\n");
  print_string (string_of_int (tak 5 23 7) ^ "\n");
  print_string (string_of_int (tak 9 1 0) ^ "\n");
  print_string (string_of_int (tak 1 1 1) ^ "\n");
  print_string (string_of_int (tak 0 42 0) ^ "\n");
  print_string (string_of_int (tak 23498 98734 98776) ^ "\n")