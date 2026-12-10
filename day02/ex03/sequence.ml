let sequence (n : int) =
	let rec rev (str : string list) (res : string list) =
		match str with
		| [] -> res
		| elem :: left -> rev left (elem :: res) in

	let rec construct_next (str : string list) (c : string) (count : int) (res : string list) =
    match str with
    | [] -> if count = 0 then
          rev res []
        else
          rev (c :: (string_of_int count) :: res) []
    | elem :: left when elem = c -> construct_next left elem (count + 1) res
    | elem :: left -> if count = 0 then
              construct_next left elem 1 res
              else
              construct_next left elem 1 (c :: (string_of_int count) :: res) in

	let rec to_string (lst : string list) (str : string) =
		match lst with
		| [] -> str
		| elem :: left -> to_string left (str ^ elem) in

	let rec nTh_rank (count : int) (str : string list) =
		if count >= n then
			to_string str ""
		else
			nTh_rank (count + 1) (construct_next str " " 0 []) in

	if n < 0 then
		""
	else
		nTh_rank 0 ["1"]

let () =
	print_endline (sequence 0);
	print_endline (sequence 1);
	print_endline (sequence 2);
	print_endline (sequence 3);
	print_endline (sequence 4);
	print_endline (sequence 5);
	print_endline (sequence 6);
	print_endline (sequence 50);