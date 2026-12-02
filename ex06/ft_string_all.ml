let is_digit (c : char) =
	c >= '0' && c <= '9'

let is_lower (c : char) =
	c >= 'a' && c <= 'z'

let rec loop (func : (char -> bool)) (str : string) (len : int) (index : int) =
	let res = ref (func (String.get str index)) in
	if (!res == true && index < len - 1) then
		res := loop func str len (index + 1);
	!res

let ft_string_all (func : (char -> bool)) (str : string) =
	let len = String.length str in
	let index = 0 in
	loop func str len index

(* let main () =
	print_string (string_of_bool (ft_string_all is_digit "0123456789") ^ "\n");
	print_string (string_of_bool (ft_string_all is_digit "012f345W6D7F89") ^ "\n");
	print_string (string_of_bool (ft_string_all is_lower "seojfhsiofns") ^ "\n");
	print_string (string_of_bool (ft_string_all is_lower "sjfbnsnefses45sefse") ^ "\n")

let () = main () *)