let ft_sum (func : (int -> float)) (lower : int) (upper : int) =
  let rec loop (sum : float) (i : int) =
    if i > upper then
      sum
    else
      loop (sum +. func i) (i + 1) in
  if lower > upper then
    nan
  else
    loop 0. lower

let () =
  print_endline (string_of_float (ft_sum (fun i -> float_of_int (i * i)) 1 10));
  print_endline (string_of_float (ft_sum (fun i -> float_of_int (i * i)) 1 1));
  print_endline (string_of_float (ft_sum (fun i -> float_of_int (i * i)) 1 (-10)));
  print_endline (string_of_float (ft_sum (fun i -> float_of_int ((i - 6) / i)) 1 10))
