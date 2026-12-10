type phosphate = string
type deoxyribose = string
type nucleobase = A | T | C | G | None
type nucleotide = phosphate * deoxyribose * nucleobase
type helix = nucleotide list

let generate_nucleotide : char -> nucleotide = function
  | 'A' -> ("phosphate", "deoxyribose", A)
  | 'T' -> ("phosphate", "deoxyribose", T)
  | 'C' -> ("phosphate", "deoxyribose", C)
  | 'G' -> ("phosphate", "deoxyribose", G)
  | _ -> ("phosphate", "deoxyribose", None)

let print_nucleotide (nucl : nucleotide) =
  let (a, b, c) = nucl in
  print_string ("(" ^ a ^ ", " ^ b ^ ", ");
  match c with
  | A -> print_endline "A)"
  | T -> print_endline "T)"
  | C -> print_endline "C)"
  | G -> print_endline "G)"
  | None -> print_endline "None)"

let generate_helix (n : int) : helix =
  let rec create_helix_loop (count : int) (res : helix) =
    if (count <= 0) then
      res
    else
      let r = Random.int 4 in
      match r with
      | 0 -> create_helix_loop (count - 1) (generate_nucleotide 'A' :: res)
      | 1 -> create_helix_loop (count - 1) (generate_nucleotide 'T' :: res)
      | 2 -> create_helix_loop (count - 1) (generate_nucleotide 'C' :: res)
      | 3 -> create_helix_loop (count - 1) (generate_nucleotide 'G' :: res)
      | _ -> create_helix_loop (count - 1) (generate_nucleotide ' ' :: res) in
  create_helix_loop n []

let helix_to_string (h : helix) =
  let resolve_nucleobase = function
    | A -> "A"
    | T -> "T"
    | C -> "C"
    | G -> "G"
    | None -> " " in
  
  let rec create_string (res : string) = function
    | [] -> res
    | (_, _, n) :: left -> create_string (res ^ (resolve_nucleobase n)) left in
  
  create_string "" h

let complementary_helix (h : helix) : helix =
  let rec rev (res : helix) = function
    | [] -> res
    | elem :: left -> rev (elem :: res) left in
  
  let compl_base = function
    | A -> 'T'
    | T -> 'A'
    | C -> 'G'
    | G -> 'C'
    | None -> ' ' in

  let rec gen_complementary (res : helix) = function
    | [] -> rev [] res
    | (_, _, n) :: left -> gen_complementary (generate_nucleotide (compl_base n) :: res) left in
  
  gen_complementary [] h

let () =
  Random.self_init ();
  let h1 = generate_helix 8 in
  let h2 = complementary_helix h1 in
  print_endline (helix_to_string h1);
  print_endline (helix_to_string h2)