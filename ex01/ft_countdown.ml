let rec ft_countdown (x : int) = 
	if x <= 0 then
		print_char '0'
	else
		print_int x;
	print_char '\n';
	if x > 0 then
		ft_countdown (x - 1)

(* let main () =
	ft_countdown 3;
	ft_countdown (-1);
	ft_countdown 0;
	ft_countdown 10

let () = main () *)