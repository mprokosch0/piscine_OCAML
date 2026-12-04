let rec iter (func : (int -> int)) (x : int) (n : int) =
  if n < 0 then
    -1
  else if n = 0 then
    x
  else
    iter func (func x) (n - 1)

let () =
  print_endline (string_of_int (iter (fun (x : int) -> x * x) 2 4));
  print_endline (string_of_int (iter (fun (x : int) -> x * 2) 2 4));
  print_endline (string_of_int (iter (fun (x : int) -> x + 3) 0 100))