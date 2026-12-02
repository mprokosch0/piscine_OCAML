let is_lower (c : char) = 
	c >= 'a' && c <= 'z'

let is_upper (c : char) = 
	c >= 'A' && c <= 'Z'

let rec ft_rot_n (rot : int) (str : string) =
	let rot_char (c : char) =
		if (is_lower c) then
			char_of_int (((int_of_char c) + rot - 97) mod 26 + 97)
		else if (is_upper c) then
			char_of_int (((int_of_char c) + rot - 65) mod 26 + 65)
		else
			c; in
	String.map rot_char str
	
(* let main () =
	print_string (ft_rot_n 1 "abcdefghijklmnopqrstuvwxyz" ^ "\n");
	print_string (ft_rot_n 13 "abcdefghijklmnopqrstuvwxyz" ^ "\n");
	print_string (ft_rot_n 42 "0123456789" ^ "\n");
	print_string (ft_rot_n 2 "OI2EAS67B9" ^ "\n");
	print_string (ft_rot_n 0 "Damned !" ^ "\n");
	print_string (ft_rot_n 42 "" ^ "\n");
	print_string (ft_rot_n 1 "NBzlk qnbjr" ^ "\n")

let () = main () *)