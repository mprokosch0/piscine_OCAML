let rec inner_loop (i : int) (j : int) (k : int) =
	print_int i;
	print_int j;
	print_int k;
	if i <> 7 || j <> 8 || k <> 9 then
		print_string ", ";
	if k < 9 then
		inner_loop i j (k + 1)

let rec middle_loop (i : int) (j : int) =
	let k = j + 1 in
	inner_loop i j k;
	if (j < 8) then
		middle_loop i (j + 1)

let rec outer_loop (i : int) =
	let j = i + 1 in
	middle_loop i j;
	if i < 7 then
		outer_loop (i + 1)

let ft_print_comb () =
	let i = 0 in
	outer_loop i;
	print_string "\n"

(* let main () =
	ft_print_comb ()

let () = main () *)