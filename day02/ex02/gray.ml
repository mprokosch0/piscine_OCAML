let gray (n : int) =
  let max_nb = 1 lsl n in

  let to_gray (nb : int) = nb lxor (nb lsr 1) in

  let rec to_binary_string (nb : int) (res : string) (n : int) =
    let res = res ^ (if nb mod 2 = 1 then "1" else "0") in
    if nb < 2 && n > 0 then
      to_binary_string (nb / 2) res (n - 1)
    else if nb < 2 then
      let len = String.length res in
      String.init len (fun i -> res.[len - 1 - i])
    else
      to_binary_string (nb / 2) res (n - 1) in

  let rec fill_tab (count : int) (lst : string list) =
    if count < 0 then
      lst
    else
      fill_tab (count - 1) ((to_binary_string (to_gray count) "" (n - 1)) :: lst) in

  let rec print_list (lst : string list) =
    match lst with
    | [] -> print_newline ()
    | elem :: left -> (print_string (elem ^ " "); print_list left) in

  if n <= 0 then
    ()
  else
    print_list (fill_tab (max_nb - 1) [])

let () =
  gray 0;
  gray 1;
  gray 2;
  gray 3;
  gray 4