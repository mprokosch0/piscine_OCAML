let rec loop (str : string) (idx1 : int) (idx2 : int) =
	let res = ref true in
	if idx1 < idx2 then
		if (String.get str idx1) != (String.get str idx2) then
			res := false
		else
			res := loop str (idx1 + 1) (idx2 - 1);
	!res

let ft_is_palindrome (str : string) =
	let res = ref false in
	let len = (String.length str) in
	let index = 0 in
	if len == 0 then
		res := true
	else
		res := (loop str index (len - 1));
	!res

(* let main () =
	print_string (string_of_bool (ft_is_palindrome "kayak") ^ "\n");
	print_string (string_of_bool (ft_is_palindrome "kayyak") ^ "\n");
	print_string (string_of_bool (ft_is_palindrome "mandarine") ^ "\n");
	print_string (string_of_bool (ft_is_palindrome "car") ^ "\n");
	print_string (string_of_bool (ft_is_palindrome "") ^ "\n")

let () = main () *)