let rec repeat_x (n : int) =
  let rec loop (str : string) (n : int) =
    if n == 0 then
      str
    else
      loop (str ^ "x") (n - 1) in
  if n < 0 then
    "Error"
  else
    loop "" n

let () =
  print_string (repeat_x (-1) ^ "\n");
  print_string (repeat_x 5 ^ "\n");
  print_string (repeat_x 0 ^ "\n");
  print_string (repeat_x 10 ^ "\n")
