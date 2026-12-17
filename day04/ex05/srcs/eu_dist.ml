let eu_dist (arr1 : float array) (arr2 : float array) : float =
  let sum = ref 0. in
  for i = 0 to (Array.length arr1) - 1
  do
    sum := !sum +. ((arr1.(i) -. arr2.(i)) ** 2.)
  done;
  sqrt !sum

let () =
  Printf.printf "%f\n" (eu_dist [|1.|] [|3.|]);
  Printf.printf "%f\n" (eu_dist [|1.; 1.|] [|3.; 3.|]);
  Printf.printf "%f\n" (eu_dist [|1.; 1.; 1.|] [|3.; 3.; 3.|]);
  Printf.printf "%f\n" (eu_dist [|1.; 1.; 1.|] [|3.; 3.; 3.|]);
  Printf.printf "%f\n" (eu_dist [|1.; 2.; 3.|] [|3.; 2.; 1.|]);
  Printf.printf "%f\n" (eu_dist [|1.; 2.; 3.|] [|1.; 2.; 3.|])