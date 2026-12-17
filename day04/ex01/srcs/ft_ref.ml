type 'a ft_ref = {mutable content : 'a}

let return (elem : 'a) : 'a ft_ref =
  {content = elem}

let get (elem : 'a ft_ref) : 'a =
  elem.content
  
let set (elem : 'a ft_ref) (value : 'a) =
  elem.content <- value

let bind (elem : 'a ft_ref) (func : 'a -> 'b ft_ref) : 'b ft_ref =
  func (get elem)

let () =
  let a = return 5 in
  Printf.printf "a = %d\n" (get a);
  set a 93;
  Printf.printf "a = %d\n" (get a);
  let b = bind a (fun (x) -> return (char_of_int (get a))) in
  Printf.printf "b = %c\n" (get b)