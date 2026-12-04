let leibniz_pi (delta : float) =
  let func (i : int) = (if (i mod 2) = 0 then 1. else -1.) /. float_of_int((2 * i) + 1) in
  let rec loop (sum : float) (i : int) =
    let diff = (atan 1.) -. sum in
    if ((if diff < 0. then -. diff else diff)) <= delta then
      i
    else
      loop (sum +. func i) (i + 1) in
  if (delta < 0.) then
    -1
  else
    loop 0. 0

let () =
  print_endline (string_of_int (leibniz_pi 1.));
  print_endline (string_of_int (leibniz_pi 0.1));
  print_endline (string_of_int (leibniz_pi 0.01));
  print_endline (string_of_int (leibniz_pi 0.001));
  print_endline (string_of_int (leibniz_pi 0.0001));
  print_endline (string_of_int (leibniz_pi 0.00001));
  print_endline (string_of_int (leibniz_pi 0.0000001))
