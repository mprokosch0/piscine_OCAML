let rec hfs_f (n : int) =
  if n < 0 then
    -1
  else if n = 0 then
    1
  else
    n - (hfs_m (hfs_f (n - 1)))
  
and hfs_m (n : int) =
  if n < 0 then
    -1
  else if n = 0 then
    0
  else
    n - (hfs_f (hfs_m (n - 1)))
  
let () =
  print_string (string_of_int (hfs_m 0) ^ "\n");
  print_string (string_of_int (hfs_f 0) ^ "\n");
  print_string (string_of_int (hfs_m (-79)) ^ "\n");
  print_string (string_of_int (hfs_f (-79)) ^ "\n");
  print_string (string_of_int (hfs_m 4) ^ "\n");
  print_string (string_of_int (hfs_f 4) ^ "\n")
