let sum (x : float) (y : float) : float =
  x +. y

let () =
  Printf.printf "%.3f\n" (sum 1. 2.);
  Printf.printf "%.3f\n" (sum 0.1 0.2);
  Printf.printf "%.3f\n" (sum 1.2 1.3);
  Printf.printf "%.3f\n" (sum 0.5 1.5);
  Printf.printf "%.3f\n" (sum 10.2 0.7);
  Printf.printf "%.3f\n" (sum 0.21 2.12)
