let rec loop (res : int ref) (x : int) (y : int ref) =
	res := !res * x;
	y := !y - 1;
	if (!y > 0) then
		loop res x y

let ft_power (x : int) (y : int) =
	let res = ref x in
	let exp = ref (y - 1) in
	if y == 0 then
		res := 1
	else
		loop res x exp;
	!res

(* let main () =
	print_int (ft_power 2 2);
	print_char '\n';
	print_int (ft_power 0 2);
	print_char '\n';
	print_int (ft_power 2 0);
	print_char '\n';
	print_int (ft_power 5 2);
	print_char '\n';
	print_int (ft_power 3 3);
	print_char '\n'

let () = main () *)