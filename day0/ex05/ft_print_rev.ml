let rec loop (index : int) (str : string) =
	print_char (String.get str index);
	if index > 0 then
		loop (index - 1) str

let ft_print_rev (str : string) =
	let index = ((String.length str) - 1) in
	if (index >= 0) then
		loop index str;
	print_char '\n'

(* let main () =
	ft_print_rev "Hello world !";
	ft_print_rev "demain hier";
	ft_print_rev "";
	ft_print_rev "kayak";
	ft_print_rev "! dlrow olleH"

let () = main () *)
