let rec inner_loop (i : int) (j : int) =
	print_int i;
	print_char ' ';
	print_int j;
	if (i <> 98 && i <> 99) then
		(print_char ','; print_char ' ');
	if (j < 99) then
		inner_loop i (j + 1)

let rec outer_loop (i : int) =
	let j = i + 1 in
	inner_loop i j;
	if i < 98 then
		outer_loop (i + 1)

let ft_print_comb2 () =
	let i = 0 in
	outer_loop i;
	print_string "\n"

(* let main () = 
	ft_print_comb2 ()

let () = main () *)