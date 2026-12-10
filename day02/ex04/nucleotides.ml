type phosphate = string
type deoxyribose = string
type nucleobase = A | T | C | G | None
type nucleotide = phosphate * deoxyribose * nucleobase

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

let () =
  print_nucleotide (generate_nucleotide 'A');
  print_nucleotide (generate_nucleotide 'K');
  print_nucleotide (generate_nucleotide 'C');
  print_nucleotide (generate_nucleotide 'G');
  print_nucleotide (generate_nucleotide ' ');
  print_nucleotide (generate_nucleotide '[');
  print_nucleotide (generate_nucleotide 'T')
