type phosphate = string
type deoxyribose = string
type nucleobase = A | T | C | G | U | None
type nucleotide = phosphate * deoxyribose * nucleobase
type helix = nucleotide list
type rna = nucleobase list

let generate_nucleotide : char -> nucleotide = function
  | 'A' -> ("phosphate", "deoxyribose", A)
  | 'T' -> ("phosphate", "deoxyribose", T)
  | 'C' -> ("phosphate", "deoxyribose", C)
  | 'G' -> ("phosphate", "deoxyribose", G)
  | 'U' -> ("phosphate", "deoxyribose", U)
  | _ -> ("phosphate", "deoxyribose", None)

let print_nucleotide (nucl : nucleotide) =
  let (a, b, c) = nucl in
  print_string ("(" ^ a ^ ", " ^ b ^ ", ");
  match c with
  | A -> print_endline "A)"
  | T -> print_endline "T)"
  | C -> print_endline "C)"
  | G -> print_endline "G)"
  | U -> print_endline "U)"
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

let resolve_nucleobase = function
    | A -> "A"
    | T -> "T"
    | C -> "C"
    | G -> "G"
    | U -> "U"
    | None -> " "

let helix_to_string (h : helix) =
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
    | U -> 'U'
    | None -> ' ' in

  let rec gen_complementary (res : helix) = function
    | [] -> rev [] res
    | (_, _, n) :: left -> gen_complementary (generate_nucleotide (compl_base n) :: res) left in
  
  gen_complementary [] h

let generate_rna (h : helix) : rna =
  let rec rev (res : rna) = function
    | [] -> res
    | elem :: left -> rev (elem :: res) left in

  let rec loop_modify_T (res : rna) = function
    | [] -> rev [] res
    | (_, _, elem) :: left when elem = T -> loop_modify_T (U :: res) left
    | (_, _, elem) :: left -> loop_modify_T (elem :: res) left in
  
  loop_modify_T [] (complementary_helix h)

let rec print_rna = function
  | [] -> print_newline ()
  | elem :: left -> print_string (resolve_nucleobase elem); print_rna left

let () =
  Random.self_init ();
  let h1 = generate_helix 8 in
  let h2 = generate_rna h1 in
  print_endline (helix_to_string h1);
  print_rna h2