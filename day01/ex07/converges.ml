let rec converges (func : ('a -> 'a)) (x : 'a) (n : int) =
  if n < 0 then
    false
  else if func x = x then
    true
  else
    converges func (func x) (n - 1)

let () =
  print_endline (string_of_bool (converges (( * ) 2) 2 5));
  print_endline (string_of_bool (converges (fun (x : int) -> x / 2) 2 3));
  print_endline (string_of_bool (converges (fun (x : int) -> x / 2) 2 2))