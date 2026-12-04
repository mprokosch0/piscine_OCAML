
let repeat_string ?(str : string = "x") (n : int) =
  let rec loop (res : string) (rep : string) (n : int) =
    if n == 0 then
      res
    else
      loop (res ^ rep) rep (n - 1) in
  if n < 0 then
    "Error"
  else
	loop "" str n

let () =
	print_string (repeat_string (-1) ^ "\n");
	print_string (repeat_string 0 ^ "\n");
	print_string (repeat_string 10 ^ "\n");
  print_string (repeat_string ~str:"what" 3 ^ "\n");
	print_string (repeat_string ~str:"a" 2 ^ "\n")
