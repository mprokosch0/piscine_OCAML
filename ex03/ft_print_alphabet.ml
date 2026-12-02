let rec loop (c : char ref) (last : char) =
	print_char !c;
	if (!c != last) then
		(c := char_of_int (int_of_char (!c) + 1);
		loop c last)

let ft_print_alphabet () =
	let start = ref 'a' in
	let last = char_of_int (int_of_char (!start) + 25) in
	loop start last;
	print_char '\n'

(* let main () =
	ft_print_alphabet ()

let () = main () *)